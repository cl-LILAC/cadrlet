#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#define _POSIX_C_SOURCE 200809L

#include "cadrlet_tty.h"

#include <errno.h>
#include <fcntl.h>
#include <netdb.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <poll.h>
#include <signal.h>
#include <stdio.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/socket.h>
#include <sys/types.h>
#include <sys/un.h>
#include <termios.h>
#include <time.h>
#include <unistd.h>

static struct termios g_saved_termios;
static int g_termios_saved = 0;
static int g_sig_pipe[2] = {-1, -1};

static void sig_handler(int sig) {
    int saved = errno;
    uint8_t tag = 0;
    if (sig == SIGWINCH) tag = CADRLET_SIG_WINCH;
    else if (sig == SIGINT) tag = CADRLET_SIG_INT;
    else if (sig == SIGTERM) tag = CADRLET_SIG_TERM;
    if (tag && g_sig_pipe[1] >= 0) {
        ssize_t unused = write(g_sig_pipe[1], &tag, 1);
        (void)unused;
    }
    errno = saved;
}

int cadrlet_isatty(int fd) {
    return isatty(fd) ? 1 : 0;
}

int cadrlet_tty_enter_raw(int fd) {
    struct termios raw;
    if (tcgetattr(fd, &g_saved_termios) < 0) return -1;
    g_termios_saved = 1;
    raw = g_saved_termios;
    raw.c_iflag &= (tcflag_t)~(IGNBRK | BRKINT | PARMRK | ISTRIP | INLCR | IGNCR | ICRNL | IXON);
    raw.c_oflag &= (tcflag_t)~(OPOST);
    raw.c_lflag &= (tcflag_t)~(ECHO | ECHONL | ICANON | ISIG | IEXTEN);
    raw.c_cflag &= (tcflag_t)~(CSIZE | PARENB);
    raw.c_cflag |= CS8;
    raw.c_cc[VMIN] = 0;
    raw.c_cc[VTIME] = 0;
    if (tcsetattr(fd, TCSAFLUSH, &raw) < 0) return -1;
    return 0;
}

int cadrlet_tty_leave_raw(int fd) {
    if (!g_termios_saved) return 0;
    g_termios_saved = 0;
    return tcsetattr(fd, TCSAFLUSH, &g_saved_termios) < 0 ? -1 : 0;
}

int cadrlet_tty_size(int fd, int *out_rows, int *out_cols) {
    struct winsize ws;
    memset(&ws, 0, sizeof(ws));
    if (ioctl(fd, TIOCGWINSZ, &ws) < 0) return -1;
    if (out_rows) *out_rows = ws.ws_row > 0 ? (int)ws.ws_row : 37;
    if (out_cols) *out_cols = ws.ws_col > 0 ? (int)ws.ws_col : 128;
    return 0;
}

int cadrlet_signals_init(void) {
    struct sigaction sa;
    if (g_sig_pipe[0] >= 0) return 0;
    if (pipe(g_sig_pipe) < 0) return -1;
    for (int i = 0; i < 2; i++) {
        int fl = fcntl(g_sig_pipe[i], F_GETFL, 0);
        if (fl >= 0) (void)fcntl(g_sig_pipe[i], F_SETFL, fl | O_NONBLOCK);
        int fdfl = fcntl(g_sig_pipe[i], F_GETFD, 0);
        if (fdfl >= 0) (void)fcntl(g_sig_pipe[i], F_SETFD, fdfl | FD_CLOEXEC);
    }
    memset(&sa, 0, sizeof(sa));
    sa.sa_handler = sig_handler;
    sigemptyset(&sa.sa_mask);
    sa.sa_flags = SA_RESTART;
    (void)sigaction(SIGWINCH, &sa, NULL);
    (void)sigaction(SIGINT, &sa, NULL);
    (void)sigaction(SIGTERM, &sa, NULL);
    (void)signal(SIGPIPE, SIG_IGN);
    return 0;
}

int cadrlet_signal_fd(void) {
    return g_sig_pipe[0];
}

int cadrlet_signal_drain(uint8_t *buf, int cap) {
    if (g_sig_pipe[0] < 0 || !buf || cap <= 0) return 0;
    /* Bounce through C stack memory so read(2) never hits EFAULT on an SBCL
     * gencgc PROT_READ write-barrier page. */
    uint8_t tmp[64];
    int want = cap < (int)sizeof(tmp) ? cap : (int)sizeof(tmp);
    ssize_t n = read(g_sig_pipe[0], tmp, (size_t)want);
    if (n < 0) return (errno == EAGAIN || errno == EWOULDBLOCK) ? 0 : -1;
    if (n > 0) memcpy(buf, tmp, (size_t)n);
    return (int)n;
}

int cadrlet_set_nonblock(int fd, int enable) {
    int fl = fcntl(fd, F_GETFL, 0);
    if (fl < 0) return -1;
    if (enable) fl |= O_NONBLOCK;
    else fl &= ~O_NONBLOCK;
    return fcntl(fd, F_SETFL, fl) < 0 ? -1 : 0;
}

int cadrlet_poll_multi(const int *fds, int n, int timeout_ms, uint16_t *revents_out) {
    return cadrlet_poll_io(fds, n, timeout_ms, revents_out, -1);
}

int cadrlet_poll_io(const int *fds, int n, int timeout_ms, uint16_t *revents_out, int write_fd) {
    struct pollfd pfds[64];
    if (n <= 0) return 0;
    if (n > 64) n = 64;
    for (int i = 0; i < n; i++) {
        pfds[i].fd = fds[i];
        pfds[i].events = (fds[i] >= 0) ? POLLIN : 0;
        if (write_fd >= 0 && fds[i] == write_fd) pfds[i].events |= POLLOUT;
        pfds[i].revents = 0;
    }
    int rc = poll(pfds, (nfds_t)n, timeout_ms);
    if (rc < 0) {
        if (errno == EINTR) {
            for (int i = 0; i < n; i++) revents_out[i] = 0;
            return 0;
        }
        return -1;
    }
    for (int i = 0; i < n; i++) {
        uint16_t m = 0;
        if (pfds[i].revents & POLLIN) m |= CADRLET_POLL_IN;
        if (pfds[i].revents & POLLOUT) m |= CADRLET_POLL_OUT;
        if (pfds[i].revents & (POLLERR | POLLNVAL)) m |= CADRLET_POLL_ERR;
        if (pfds[i].revents & POLLHUP) m |= CADRLET_POLL_HUP;
        revents_out[i] = m;
    }
    return rc;
}

int cadrlet_read_fd(int fd, uint8_t *buf, int cap) {
    if (fd < 0 || !buf || cap <= 0) return -1;
    /* Always read into C stack memory first, then memcpy into BUF.
     * On SBCL gencgc without soft card marks (e.g., 32-bit x86), promoted Lisp
     * heap pages are mprotect(PROT_READ); kernel copy_to_user() returns EFAULT
     * (and drops TTY bytes!) instead of raising SIGSEGV for the write barrier. */
    uint8_t tmp[4096];
    int want = cap < (int)sizeof(tmp) ? cap : (int)sizeof(tmp);
    for (;;) {
        ssize_t n = read(fd, tmp, (size_t)want);
        if (n < 0) {
            if (errno == EINTR) continue;
            if (errno == EAGAIN || errno == EWOULDBLOCK) return -2;
            return -1;
        }
        if (n > 0) {
            memcpy(buf, tmp, (size_t)n);
            /* Scrub stack copy (stdin may carry Wi-Fi passphrases or tokens). */
            volatile uint8_t *p = tmp;
            for (ssize_t i = 0; i < n; i++) p[i] = 0;
        }
        return (int)n;
    }
}

/* The WebSocket transport owns the queue. Never block the UI on a slow peer. */
int cadrlet_socket_send(int fd, const uint8_t *buf, int len) {
    if (fd < 0 || len <= 0) return -1;
    ssize_t n;
    do {
        n = send(fd, buf, (size_t)len, MSG_NOSIGNAL | MSG_DONTWAIT);
    } while (n < 0 && errno == EINTR);
    if (n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK)) return -2;
    return (int)n;
}

int cadrlet_write_all(int fd, const uint8_t *buf, int len) {
    int off = 0;
    while (off < len) {
        ssize_t n = write(fd, buf + off, (size_t)(len - off));
        if (n < 0) {
            if (errno == EINTR) continue;
            if (errno == EAGAIN || errno == EWOULDBLOCK) {
                struct pollfd p;
                p.fd = fd;
                p.events = POLLOUT;
                p.revents = 0;
                if (poll(&p, 1, 2000) <= 0) return -1;
                continue;
            }
            return -1;
        }
        off += (int)n;
    }
    return off;
}

int cadrlet_close_fd(int fd) {
    if (fd < 0) return 0;
    return close(fd);
}

int cadrlet_cancel_pipe(int *reader, int *writer) {
    int fds[2];
    *reader = *writer = -1;
#ifdef __linux__
    if (pipe2(fds, O_CLOEXEC) < 0) return -1;
#else
    if (pipe(fds) < 0) return -1;
    if (fcntl(fds[0], F_SETFD, FD_CLOEXEC) < 0 ||
        fcntl(fds[1], F_SETFD, FD_CLOEXEC) < 0) {
        close(fds[0]);
        close(fds[1]);
        return -1;
    }
#endif
    *reader = fds[0];
    *writer = fds[1];
    return 0;
}

int cadrlet_tcp_connect(const char *host, int port, int timeout_ms) {
    return cadrlet_tcp_connect_cancel(host, port, timeout_ms, -1);
}

int cadrlet_tcp_connect_cancel(const char *host, int port, int timeout_ms, int cancel_fd) {
    const int64_t deadline = cadrlet_monotonic_ms() + (timeout_ms > 0 ? timeout_ms : 3000);
    struct addrinfo hints, *res = NULL, *rp = NULL;
    char port_str[16];
    int sock = -1;

    if (!host || port <= 0 || port > 65535) return -1;
    snprintf(port_str, sizeof(port_str), "%d", port);
    memset(&hints, 0, sizeof(hints));
    hints.ai_family = AF_UNSPEC;
    hints.ai_socktype = SOCK_STREAM;

    if (getaddrinfo(host, port_str, &hints, &res) != 0) return -1;

    for (rp = res; rp != NULL; rp = rp->ai_next) {
        struct pollfd p[2] = {{-1, POLLOUT, 0}, {cancel_fd, POLLIN, 0}};
        if (cadrlet_monotonic_ms() >= deadline ||
            (cancel_fd >= 0 && poll(&p[1], 1, 0) > 0)) break;
        sock = socket(rp->ai_family, rp->ai_socktype, rp->ai_protocol);
        if (sock < 0) continue;
        (void)fcntl(sock, F_SETFD, FD_CLOEXEC);
        if (cadrlet_set_nonblock(sock, 1) < 0) {
            close(sock);
            sock = -1;
            continue;
        }

        int rc = connect(sock, rp->ai_addr, rp->ai_addrlen);
        if (rc == 0) {
            break;
        }
        if (errno == EINPROGRESS) {
            p[0].fd = sock;
            int pr;
            do {
                int remaining = (int)(deadline - cadrlet_monotonic_ms());
                pr = remaining > 0 ? poll(p, 2, remaining) : 0;
            } while (pr < 0 && errno == EINTR);
            if (pr > 0 && !p[1].revents && (p[0].revents & POLLOUT)) {
                int so_err = 0;
                socklen_t slen = sizeof(so_err);
                if (getsockopt(sock, SOL_SOCKET, SO_ERROR, &so_err, &slen) == 0 && so_err == 0) {
                    break;
                }
            }
        }
        close(sock);
        sock = -1;
    }
    freeaddrinfo(res);
    if (sock >= 0) {
        int one = 1;
        (void)setsockopt(sock, IPPROTO_TCP, TCP_NODELAY, &one, sizeof(one));
    }
    return sock;
}

int cadrlet_unix_connect(const char *path) {
    struct sockaddr_un addr;
    int sock;
    size_t plen;

    if (!path) return -1;
    plen = strlen(path);
    if (plen == 0 || plen >= sizeof(addr.sun_path)) return -1;

    sock = socket(AF_UNIX, SOCK_STREAM, 0);
    if (sock < 0) return -1;
    (void)fcntl(sock, F_SETFD, FD_CLOEXEC);

    memset(&addr, 0, sizeof(addr));
    addr.sun_family = AF_UNIX;
    memcpy(addr.sun_path, path, plen + 1);

    if (connect(sock, (struct sockaddr *)&addr, sizeof(addr)) < 0) {
        close(sock);
        return -1;
    }
    return sock;
}

static speed_t map_baud(int baud) {
    switch (baud) {
        case 9600: return B9600;
        case 19200: return B19200;
        case 38400: return B38400;
        case 57600: return B57600;
        case 115200: return B115200;
        default: return B115200;
    }
}

int cadrlet_open_serial(const char *path, int baud) {
    struct termios tio;
    int fd = open(path, O_RDWR | O_NOCTTY | O_NONBLOCK);
    if (fd < 0) return -1;
    (void)fcntl(fd, F_SETFD, FD_CLOEXEC);
    memset(&tio, 0, sizeof(tio));
    if (tcgetattr(fd, &tio) < 0) {
        close(fd);
        return -1;
    }
    speed_t spd = map_baud(baud);
    cfsetispeed(&tio, spd);
    cfsetospeed(&tio, spd);
    tio.c_iflag &= (tcflag_t)~(IGNBRK | BRKINT | PARMRK | ISTRIP | INLCR | IGNCR | ICRNL | IXON | IXOFF);
    tio.c_oflag &= (tcflag_t)~OPOST;
    tio.c_lflag &= (tcflag_t)~(ECHO | ECHONL | ICANON | ISIG | IEXTEN);
    tio.c_cflag &= (tcflag_t)~(CSIZE | PARENB | CSTOPB);
    tio.c_cflag |= (CS8 | CREAD | CLOCAL);
    tio.c_cc[VMIN] = 0;
    tio.c_cc[VTIME] = 0;
    if (tcsetattr(fd, TCSANOW, &tio) < 0) {
        close(fd);
        return -1;
    }
    return fd;
}

int64_t cadrlet_monotonic_ms(void) {
    struct timespec ts;
    if (clock_gettime(CLOCK_MONOTONIC, &ts) < 0) return 0;
    return (int64_t)ts.tv_sec * 1000 + (int64_t)(ts.tv_nsec / 1000000);
}
