#ifndef CADRLET_TTY_H
#define CADRLET_TTY_H

#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

/* Poll revents flags returned by cadrlet_poll_multi */
#define CADRLET_POLL_IN   1
#define CADRLET_POLL_OUT  2
#define CADRLET_POLL_ERR  4
#define CADRLET_POLL_HUP  8

/* Signal tags written to signal self-pipe */
#define CADRLET_SIG_WINCH 1
#define CADRLET_SIG_INT   2
#define CADRLET_SIG_TERM  3

/* Terminal raw mode and size */
int cadrlet_isatty(int fd);
int cadrlet_tty_enter_raw(int fd);
int cadrlet_tty_leave_raw(int fd);
int cadrlet_tty_size(int fd, int *out_rows, int *out_cols);

/* Signals self-pipe */
int cadrlet_signals_init(void);
int cadrlet_signal_fd(void);
int cadrlet_signal_drain(uint8_t *buf, int cap);

/* Nonblocking I/O & poll */
int cadrlet_set_nonblock(int fd, int enable);
int cadrlet_poll_multi(const int *fds, int n, int timeout_ms, uint16_t *revents_out);
int cadrlet_poll_io(const int *fds, int n, int timeout_ms, uint16_t *revents_out, int write_fd);
int cadrlet_socket_send(int fd, const uint8_t *buf, int len);
int cadrlet_read_fd(int fd, uint8_t *buf, int cap);
int cadrlet_write_all(int fd, const uint8_t *buf, int len);
int cadrlet_close_fd(int fd);

/* TCP client connect with timeout (portable across 32-bit musl & 64-bit glibc) */
int cadrlet_cancel_pipe(int *reader, int *writer);
int cadrlet_tcp_connect(const char *host, int port, int timeout_ms);
int cadrlet_tcp_connect_cancel(const char *host, int port, int timeout_ms, int cancel_fd);

/* AF_UNIX stream socket connect (for greetd IPC, etc.) */
int cadrlet_unix_connect(const char *path);

/* Serial port (/dev/ttyUSB0 etc.) */
int cadrlet_open_serial(const char *path, int baud);

/* Monotonic clock in milliseconds */
int64_t cadrlet_monotonic_ms(void);

#ifdef __cplusplus
}
#endif

#endif
