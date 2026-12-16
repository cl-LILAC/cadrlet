/*
 * libcadrlet_input.so — tiny LD_PRELOAD shim for cage/wlroots libinput
 *
 * Reads $CADRLET_POINTER_CONF (default ~/.config/cadrlet/pointer.conf):
 *   speed=1.20   (pointer sensitivity multiplier, 0.25 .. 3.50)
 *   tap=1        (touchpad tap-to-click: 0=off, 1=on)
 *
 * Re-checks mtime at most once every 250ms so F6 HW controls take effect
 * live inside a running cage session with zero restart and zero motion overhead.
 */
#define _GNU_SOURCE
#include <dlfcn.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <time.h>

struct libinput;
struct libinput_event;
struct libinput_event_pointer;
struct libinput_device;

enum {
    CADRLET_LI_EVENT_DEVICE_ADDED = 1,
    CADRLET_LI_EVENT_DEVICE_REMOVED = 2,
    CADRLET_LI_TAP_DISABLED = 0,
    CADRLET_LI_TAP_ENABLED = 1
};

typedef struct libinput_event *(*fn_get_event)(struct libinput *);
typedef int (*fn_event_get_type)(struct libinput_event *);
typedef struct libinput_device *(*fn_event_get_device)(struct libinput_event *);
typedef int (*fn_tap_get_finger_count)(struct libinput_device *);
typedef int (*fn_tap_set_enabled)(struct libinput_device *, int);
typedef double (*fn_ptr_double)(struct libinput_event_pointer *);

static fn_get_event            real_get_event = NULL;
static fn_event_get_type       real_event_get_type = NULL;
static fn_event_get_device     real_event_get_device = NULL;
static fn_tap_get_finger_count real_tap_finger_count = NULL;
static fn_tap_set_enabled      real_tap_set_enabled = NULL;
static fn_ptr_double           real_get_dx = NULL;
static fn_ptr_double           real_get_dy = NULL;
static fn_ptr_double           real_get_dx_unaccel = NULL;
static fn_ptr_double           real_get_dy_unaccel = NULL;

static double   g_speed = 1.0;
static int      g_tap = -1; /* -1 = untouched, 0 = off, 1 = on */
static uint32_t g_gen = 0;
static uint32_t g_applied_gen = 0;
static time_t   g_last_mtime = 0;
static off_t    g_last_size = -1;
static uint64_t g_last_check_ms = 0;
static char     g_conf_path[512];
static int      g_path_init = 0;

#define MAX_TRACKED_DEVS 32
static struct libinput_device *g_devs[MAX_TRACKED_DEVS];

static void resolve_syms(void) {
    if (!real_get_event)
        real_get_event = (fn_get_event)dlsym(RTLD_NEXT, "libinput_get_event");
    if (!real_event_get_type)
        real_event_get_type = (fn_event_get_type)dlsym(RTLD_NEXT, "libinput_event_get_type");
    if (!real_event_get_device)
        real_event_get_device = (fn_event_get_device)dlsym(RTLD_NEXT, "libinput_event_get_device");
    if (!real_tap_finger_count)
        real_tap_finger_count = (fn_tap_get_finger_count)dlsym(RTLD_NEXT, "libinput_device_config_tap_get_finger_count");
    if (!real_tap_set_enabled)
        real_tap_set_enabled = (fn_tap_set_enabled)dlsym(RTLD_NEXT, "libinput_device_config_tap_set_enabled");
    if (!real_get_dx)
        real_get_dx = (fn_ptr_double)dlsym(RTLD_NEXT, "libinput_event_pointer_get_dx");
    if (!real_get_dy)
        real_get_dy = (fn_ptr_double)dlsym(RTLD_NEXT, "libinput_event_pointer_get_dy");
    if (!real_get_dx_unaccel)
        real_get_dx_unaccel = (fn_ptr_double)dlsym(RTLD_NEXT, "libinput_event_pointer_get_dx_unaccelerated");
    if (!real_get_dy_unaccel)
        real_get_dy_unaccel = (fn_ptr_double)dlsym(RTLD_NEXT, "libinput_event_pointer_get_dy_unaccelerated");
}

static uint64_t now_mono_ms(void) {
    struct timespec ts;
    if (clock_gettime(CLOCK_MONOTONIC, &ts) != 0) return 0;
    return (uint64_t)ts.tv_sec * 1000ULL + (uint64_t)(ts.tv_nsec / 1000000L);
}

static void init_conf_path(void) {
    if (g_path_init) return;
    g_path_init = 1;
    const char *env = getenv("CADRLET_POINTER_CONF");
    if (env && env[0]) {
        snprintf(g_conf_path, sizeof(g_conf_path), "%s", env);
        return;
    }
    const char *home = getenv("HOME");
    if (home && home[0]) {
        snprintf(g_conf_path, sizeof(g_conf_path), "%s/.config/cadrlet/pointer.conf", home);
        return;
    }
    snprintf(g_conf_path, sizeof(g_conf_path), "/tmp/cadrlet-pointer.conf");
}

static void parse_conf_file(void) {
    FILE *fp = fopen(g_conf_path, "r");
    if (!fp) return;
    double speed = g_speed;
    int tap = g_tap;
    char line[128];
    while (fgets(line, sizeof(line), fp)) {
        if (strncmp(line, "speed=", 6) == 0) {
            double v = strtod(line + 6, NULL);
            if (v >= 0.25 && v <= 8.00) speed = v;
        } else if (strncmp(line, "tap=", 4) == 0) {
            int tv = atoi(line + 4);
            tap = tv ? 1 : 0;
        }
    }
    fclose(fp);
    g_speed = speed;
    g_tap = tap;
    g_gen++;
}

static void reload_if_needed(void) {
    init_conf_path();
    uint64_t now = now_mono_ms();
    if (g_last_check_ms != 0 && now >= g_last_check_ms && (now - g_last_check_ms) < 250) {
        return;
    }
    g_last_check_ms = now;
    struct stat st;
    if (stat(g_conf_path, &st) != 0) return;
    if (st.st_mtime != g_last_mtime || st.st_size != g_last_size) {
        g_last_mtime = st.st_mtime;
        g_last_size = st.st_size;
        parse_conf_file();
    }
}

static void apply_tap_to_device(struct libinput_device *dev) {
    if (!dev || g_tap < 0 || !real_tap_finger_count || !real_tap_set_enabled) return;
    if (real_tap_finger_count(dev) > 0) {
        real_tap_set_enabled(dev, g_tap ? CADRLET_LI_TAP_ENABLED : CADRLET_LI_TAP_DISABLED);
    }
}

static void track_device(struct libinput_device *dev) {
    if (!dev) return;
    for (int i = 0; i < MAX_TRACKED_DEVS; i++) {
        if (g_devs[i] == dev) return;
    }
    for (int i = 0; i < MAX_TRACKED_DEVS; i++) {
        if (g_devs[i] == NULL) {
            g_devs[i] = dev;
            apply_tap_to_device(dev);
            return;
        }
    }
}

static void untrack_device(struct libinput_device *dev) {
    if (!dev) return;
    for (int i = 0; i < MAX_TRACKED_DEVS; i++) {
        if (g_devs[i] == dev) {
            g_devs[i] = NULL;
            return;
        }
    }
}

static void apply_tap_all_if_changed(void) {
    if (g_applied_gen == g_gen || g_tap < 0) return;
    g_applied_gen = g_gen;
    for (int i = 0; i < MAX_TRACKED_DEVS; i++) {
        if (g_devs[i]) apply_tap_to_device(g_devs[i]);
    }
}

struct libinput_event *libinput_get_event(struct libinput *li) {
    resolve_syms();
    if (!real_get_event) return NULL;
    struct libinput_event *ev = real_get_event(li);
    if (!ev) return NULL;
    reload_if_needed();
    if (real_event_get_type && real_event_get_device) {
        int ty = real_event_get_type(ev);
        struct libinput_device *dev = real_event_get_device(ev);
        if (ty == CADRLET_LI_EVENT_DEVICE_REMOVED) {
            untrack_device(dev);
        } else if (dev) {
            track_device(dev);
        }
    }
    apply_tap_all_if_changed();
    return ev;
}

double libinput_event_pointer_get_dx(struct libinput_event_pointer *ev) {
    resolve_syms();
    reload_if_needed();
    return real_get_dx ? real_get_dx(ev) * g_speed : 0.0;
}

double libinput_event_pointer_get_dy(struct libinput_event_pointer *ev) {
    resolve_syms();
    reload_if_needed();
    return real_get_dy ? real_get_dy(ev) * g_speed : 0.0;
}

double libinput_event_pointer_get_dx_unaccelerated(struct libinput_event_pointer *ev) {
    resolve_syms();
    reload_if_needed();
    return real_get_dx_unaccel ? real_get_dx_unaccel(ev) * g_speed : 0.0;
}

double libinput_event_pointer_get_dy_unaccelerated(struct libinput_event_pointer *ev) {
    resolve_syms();
    reload_if_needed();
    return real_get_dy_unaccel ? real_get_dy_unaccel(ev) * g_speed : 0.0;
}
