#ifndef GLISH_SPAWN_H
#define GLISH_SPAWN_H

#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

/* File descriptor action kinds for glish_spawn_process */
enum glish_fd_action_kind {
    GLISH_FD_DUP2  = 1,
    GLISH_FD_CLOSE = 2,
    GLISH_FD_OPEN  = 3
};

/* Portable open mode kinds (avoids hardcoding arch-specific O_* bits in Lisp) */
enum glish_open_kind {
    GLISH_OPEN_READ         = 0, /* O_RDONLY */
    GLISH_OPEN_WRITE_TRUNC  = 1, /* O_WRONLY | O_CREAT | O_TRUNC */
    GLISH_OPEN_WRITE_APPEND = 2, /* O_WRONLY | O_CREAT | O_APPEND */
    GLISH_OPEN_RDWR         = 3, /* O_RDWR   | O_CREAT */
    GLISH_OPEN_RAW          = 4  /* Use raw flags field directly */
};

/* Wait status kinds */
enum glish_wait_kind {
    GLISH_WAIT_NONE      = 0,
    GLISH_WAIT_EXITED    = 1,
    GLISH_WAIT_SIGNALED  = 2,
    GLISH_WAIT_STOPPED   = 3,
    GLISH_WAIT_CONTINUED = 4
};

/* Wait option bitflags */
enum glish_wait_flags {
    GLISH_WNOHANG    = 1 << 0,
    GLISH_WUNTRACED  = 1 << 1,
    GLISH_WCONTINUED = 1 << 2
};

/* Signal self-pipe event bytes */
enum glish_sig_tag {
    GLISH_SIG_CHLD  = 1,
    GLISH_SIG_WINCH = 2,
    GLISH_SIG_INT   = 3,
    GLISH_SIG_TSTP  = 4,
    GLISH_SIG_TERM  = 5
};

struct glish_fd_action {
    int kind;
    int fd;        /* target fd for DUP2/CLOSE/OPEN */
    int src_fd;    /* source fd for DUP2 */
    int open_kind; /* glish_open_kind for OPEN */
    int raw_flags; /* raw O_* flags when open_kind == GLISH_OPEN_RAW */
    int mode;      /* file creation mode for OPEN */
    const char *path;
};

struct glish_wait_result {
    int pid;
    int kind;
    int code;
};

/* Process spawning & waiting */
int glish_spawn_process(const char *const *argv,
                        const char *const *envp,
                        const char *cwd,
                        int pgid,
                        int set_pgid,
                        int search_path,
                        int reset_signals,
                        const struct glish_fd_action *actions,
                        int n_actions);

int glish_waitpid(int pid, int wait_flags, struct glish_wait_result *out);

/* Pipes & file descriptors */
int glish_pipe(int out_fds[2], int cloexec);
int glish_open(const char *path, int open_kind, int raw_flags, int mode);
int glish_close(int fd);
int glish_dup(int fd);
int glish_dup2(int src_fd, int dst_fd);
long glish_read(int fd, void *buf, size_t count);
long glish_write(int fd, const void *buf, size_t count);

/* Process groups, signals & TTY */
int glish_getpid(void);
int glish_getpgrp(void);
int glish_setpgid(int pid, int pgid);
int glish_tcgetpgrp(int fd);
int glish_tcsetpgrp(int fd, int pgid);
int glish_kill(int pid, int sig);
int glish_isatty(int fd);
int glish_tty_size(int fd, int *out_rows, int *out_cols);
int glish_tty_raw_enter(int fd);
int glish_tty_raw_leave(int fd, int handle);

/* Async-signal-safe self-pipe & interactive job-control signals */
int glish_signals_init(void);
int glish_setup_interactive_signals(void);
int glish_signal_fd(void);
int glish_signal_drain(uint8_t *buf, int max_bytes);
int glish_poll_fds(int fd1, int fd2, int timeout_ms);

/* Working directory & environment */
int glish_chdir(const char *path);
int glish_getcwd(char *buf, size_t buflen);
const char *glish_getenv(const char *name);
int glish_setenv(const char *name, const char *value, int overwrite);
int glish_unsetenv(const char *name);
int glish_environ_count(void);
const char *glish_environ_at(int index);

/* Diagnostics & POSIX ERE regex matching */
int glish_strerror(int errnum, char *buf, size_t buflen);
int glish_regex_match(const char *pattern, const char *text);

#ifdef __cplusplus
}
#endif

#endif /* GLISH_SPAWN_H */
