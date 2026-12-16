/* glish_spawn.c — Minimal C11 posix_spawn, TTY, and self-pipe shim for glish */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include "glish_spawn.h"

#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <regex.h>
#include <signal.h>
#include <spawn.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <termios.h>
#include <unistd.h>

extern char **environ;

static int resolve_open_flags(int open_kind, int raw_flags) {
    switch (open_kind) {
    case GLISH_OPEN_READ:
        return O_RDONLY;
    case GLISH_OPEN_WRITE_TRUNC:
        return O_WRONLY | O_CREAT | O_TRUNC;
    case GLISH_OPEN_WRITE_APPEND:
        return O_WRONLY | O_CREAT | O_APPEND;
    case GLISH_OPEN_RDWR:
        return O_RDWR | O_CREAT;
    case GLISH_OPEN_RAW:
        return raw_flags;
    default:
        return O_RDONLY;
    }
}

int glish_spawn_process(const char *const *argv,
                        const char *const *envp,
                        const char *cwd,
                        int pgid,
                        int set_pgid,
                        int search_path,
                        int reset_signals,
                        const struct glish_fd_action *actions,
                        int n_actions) {
    if (!argv || !argv[0]) {
        return -EINVAL;
    }

    posix_spawn_file_actions_t fa;
    posix_spawnattr_t attr;
    int rc;

    rc = posix_spawn_file_actions_init(&fa);
    if (rc != 0) {
        return -rc;
    }

    rc = posix_spawnattr_init(&attr);
    if (rc != 0) {
        posix_spawn_file_actions_destroy(&fa);
        return -rc;
    }

    if (cwd && cwd[0] != '\0') {
        rc = posix_spawn_file_actions_addchdir_np(&fa, cwd);
        if (rc != 0) {
            goto fail;
        }
    }

    for (int i = 0; i < n_actions; i++) {
        const struct glish_fd_action *act = &actions[i];
        switch (act->kind) {
        case GLISH_FD_DUP2:
            rc = posix_spawn_file_actions_adddup2(&fa, act->src_fd, act->fd);
            break;
        case GLISH_FD_CLOSE:
            rc = posix_spawn_file_actions_addclose(&fa, act->fd);
            break;
        case GLISH_FD_OPEN:
            if (!act->path) {
                rc = EINVAL;
            } else {
                int oflags = resolve_open_flags(act->open_kind, act->raw_flags);
                rc = posix_spawn_file_actions_addopen(&fa, act->fd, act->path,
                                                      oflags, (mode_t)act->mode);
            }
            break;
        default:
            rc = EINVAL;
            break;
        }
        if (rc != 0) {
            goto fail;
        }
    }

    short flags = 0;
    if (set_pgid) {
        flags |= POSIX_SPAWN_SETPGROUP;
        rc = posix_spawnattr_setpgroup(&attr, (pid_t)pgid);
        if (rc != 0) {
            goto fail;
        }
    }

    if (reset_signals) {
        sigset_t defset;
        sigset_t empty;
        sigemptyset(&defset);
        sigaddset(&defset, SIGINT);
        sigaddset(&defset, SIGQUIT);
        sigaddset(&defset, SIGTSTP);
        sigaddset(&defset, SIGTTIN);
        sigaddset(&defset, SIGTTOU);
        sigaddset(&defset, SIGPIPE);
        sigaddset(&defset, SIGCHLD);
        sigemptyset(&empty);

        flags |= POSIX_SPAWN_SETSIGDEF | POSIX_SPAWN_SETSIGMASK;
        rc = posix_spawnattr_setsigdefault(&attr, &defset);
        if (rc != 0) {
            goto fail;
        }
        rc = posix_spawnattr_setsigmask(&attr, &empty);
        if (rc != 0) {
            goto fail;
        }
    }

    if (flags != 0) {
        rc = posix_spawnattr_setflags(&attr, flags);
        if (rc != 0) {
            goto fail;
        }
    }

    pid_t pid = 0;
    char *const *use_argv = (char *const *)argv;
    char *const *use_envp = envp ? (char *const *)envp : environ;

    if (search_path) {
        rc = posix_spawnp(&pid, argv[0], &fa, &attr, use_argv, use_envp);
    } else {
        rc = posix_spawn(&pid, argv[0], &fa, &attr, use_argv, use_envp);
    }

    posix_spawnattr_destroy(&attr);
    posix_spawn_file_actions_destroy(&fa);

    if (rc != 0) {
        return -rc;
    }
    return (int)pid;

fail:
    posix_spawnattr_destroy(&attr);
    posix_spawn_file_actions_destroy(&fa);
    return -rc;
}

int glish_waitpid(int pid, int wait_flags, struct glish_wait_result *out) {
    if (!out) {
        return -EINVAL;
    }
    out->pid = 0;
    out->kind = GLISH_WAIT_NONE;
    out->code = 0;

    int opts = 0;
    if (wait_flags & GLISH_WNOHANG)    opts |= WNOHANG;
    if (wait_flags & GLISH_WUNTRACED)  opts |= WUNTRACED;
    if (wait_flags & GLISH_WCONTINUED) opts |= WCONTINUED;

    int status = 0;
    pid_t res;
    do {
        res = waitpid((pid_t)pid, &status, opts);
    } while (res < 0 && errno == EINTR);

    if (res < 0) {
        return -errno;
    }
    if (res == 0) {
        return 0;
    }

    out->pid = (int)res;
    if (WIFEXITED(status)) {
        out->kind = GLISH_WAIT_EXITED;
        out->code = WEXITSTATUS(status);
    } else if (WIFSIGNALED(status)) {
        out->kind = GLISH_WAIT_SIGNALED;
        out->code = WTERMSIG(status);
    } else if (WIFSTOPPED(status)) {
        out->kind = GLISH_WAIT_STOPPED;
        out->code = WSTOPSIG(status);
    } else if (WIFCONTINUED(status)) {
        out->kind = GLISH_WAIT_CONTINUED;
        out->code = 0;
    }
    return 0;
}

int glish_pipe(int out_fds[2], int cloexec) {
    if (!out_fds) {
        return -EINVAL;
    }
    int flags = cloexec ? O_CLOEXEC : 0;
    if (pipe2(out_fds, flags) < 0) {
        return -errno;
    }
    return 0;
}

int glish_open(const char *path, int open_kind, int raw_flags, int mode) {
    if (!path) {
        return -EINVAL;
    }
    int oflags = resolve_open_flags(open_kind, raw_flags) | O_CLOEXEC;
    int fd;
    do {
        fd = open(path, oflags, (mode_t)mode);
    } while (fd < 0 && errno == EINTR);
    if (fd < 0) {
        return -errno;
    }
    return fd;
}

int glish_close(int fd) {
    if (close(fd) < 0) {
        return -errno;
    }
    return 0;
}

int glish_dup(int fd) {
    int res = fcntl(fd, F_DUPFD_CLOEXEC, 0);
    if (res < 0) {
        return -errno;
    }
    return res;
}

int glish_dup2(int src_fd, int dst_fd) {
    int res;
    do {
        res = dup2(src_fd, dst_fd);
    } while (res < 0 && errno == EINTR);
    if (res < 0) {
        return -errno;
    }
    return res;
}

long glish_read(int fd, void *buf, size_t count) {
    ssize_t n;
    do {
        n = read(fd, buf, count);
    } while (n < 0 && errno == EINTR);
    if (n < 0) {
        return -(long)errno;
    }
    return (long)n;
}

long glish_write(int fd, const void *buf, size_t count) {
    ssize_t n;
    do {
        n = write(fd, buf, count);
    } while (n < 0 && errno == EINTR);
    if (n < 0) {
        return -(long)errno;
    }
    return (long)n;
}

int glish_getpid(void) {
    return (int)getpid();
}

int glish_getpgrp(void) {
    return (int)getpgrp();
}

int glish_setpgid(int pid, int pgid) {
    if (setpgid((pid_t)pid, (pid_t)pgid) < 0) {
        return -errno;
    }
    return 0;
}

int glish_tcgetpgrp(int fd) {
    pid_t res = tcgetpgrp(fd);
    if (res < 0) {
        return -errno;
    }
    return (int)res;
}

int glish_tcsetpgrp(int fd, int pgid) {
    if (tcsetpgrp(fd, (pid_t)pgid) < 0) {
        return -errno;
    }
    return 0;
}

int glish_kill(int pid, int sig) {
    if (kill((pid_t)pid, sig) < 0) {
        return -errno;
    }
    return 0;
}

int glish_isatty(int fd) {
    return isatty(fd) ? 1 : 0;
}

int glish_tty_size(int fd, int *out_rows, int *out_cols) {
    struct winsize ws;
    memset(&ws, 0, sizeof(ws));
    if (ioctl(fd, TIOCGWINSZ, &ws) < 0) {
        return -errno;
    }
    if (out_rows) *out_rows = (int)ws.ws_row;
    if (out_cols) *out_cols = (int)ws.ws_col;
    return 0;
}

#define GLISH_MAX_TTY_SLOTS 16
static struct termios g_saved_termios[GLISH_MAX_TTY_SLOTS];
static int g_saved_termios_used[GLISH_MAX_TTY_SLOTS];

int glish_tty_raw_enter(int fd) {
    int slot = -1;
    for (int i = 0; i < GLISH_MAX_TTY_SLOTS; i++) {
        if (!g_saved_termios_used[i]) {
            slot = i;
            break;
        }
    }
    if (slot < 0) {
        return -ENOSPC;
    }

    struct termios orig;
    if (tcgetattr(fd, &orig) < 0) {
        return -errno;
    }
    struct termios raw = orig;
    raw.c_iflag &= ~(unsigned int)(BRKINT | ICRNL | INPCK | ISTRIP | IXON);
    raw.c_oflag |= (unsigned int)OPOST;
    raw.c_cflag |= (unsigned int)CS8;
    raw.c_lflag &= ~(unsigned int)(ECHO | ICANON | IEXTEN | ISIG);
    raw.c_cc[VMIN] = 1;
    raw.c_cc[VTIME] = 0;

    if (tcsetattr(fd, TCSADRAIN, &raw) < 0) {
        return -errno;
    }
    g_saved_termios[slot] = orig;
    g_saved_termios_used[slot] = 1;
    return slot;
}

int glish_tty_raw_leave(int fd, int handle) {
    if (handle < 0 || handle >= GLISH_MAX_TTY_SLOTS || !g_saved_termios_used[handle]) {
        return -EINVAL;
    }
    int rc = 0;
    if (tcsetattr(fd, TCSADRAIN, &g_saved_termios[handle]) < 0) {
        rc = -errno;
    }
    g_saved_termios_used[handle] = 0;
    return rc;
}

/* Async-signal-safe self-pipe */
static int g_sig_pipe[2] = { -1, -1 };

static void glish_sig_handler(int sig) {
    int saved_errno = errno;
    uint8_t tag = 0;
    switch (sig) {
    case SIGCHLD:  tag = GLISH_SIG_CHLD;  break;
    case SIGWINCH: tag = GLISH_SIG_WINCH; break;
    case SIGINT:   tag = GLISH_SIG_INT;   break;
    case SIGTSTP:  tag = GLISH_SIG_TSTP;  break;
    case SIGTERM:  tag = GLISH_SIG_TERM;  break;
    default:       break;
    }
    if (tag != 0 && g_sig_pipe[1] >= 0) {
        ssize_t ignored = write(g_sig_pipe[1], &tag, 1);
        (void)ignored;
    }
    errno = saved_errno;
}

int glish_signals_init(void) {
    if (g_sig_pipe[0] >= 0) {
        return g_sig_pipe[0];
    }
    if (pipe2(g_sig_pipe, O_CLOEXEC | O_NONBLOCK) < 0) {
        g_sig_pipe[0] = -1;
        g_sig_pipe[1] = -1;
        return -errno;
    }

    struct sigaction sa;
    memset(&sa, 0, sizeof(sa));
    sa.sa_handler = glish_sig_handler;
    sigemptyset(&sa.sa_mask);
    sa.sa_flags = SA_RESTART;

    const int sigs[] = { SIGCHLD, SIGWINCH, SIGINT, SIGTSTP, SIGTERM };
    for (size_t i = 0; i < sizeof(sigs) / sizeof(sigs[0]); i++) {
        if (sigaction(sigs[i], &sa, NULL) < 0) {
            int err = errno;
            close(g_sig_pipe[0]);
            close(g_sig_pipe[1]);
            g_sig_pipe[0] = -1;
            g_sig_pipe[1] = -1;
            return -err;
        }
    }
    return g_sig_pipe[0];
}

int glish_signal_fd(void) {
    return g_sig_pipe[0];
}

int glish_setup_interactive_signals(void) {
    int fd = glish_signals_init();
    if (fd < 0) {
        return fd;
    }
    /* Interactive shells ignore job-control stop/tty signals so tcsetpgrp
     * never suspends the shell itself; children restore SIG_DFL via posix_spawn. */
    const int ignored[] = { SIGTSTP, SIGTTIN, SIGTTOU, SIGQUIT };
    for (size_t i = 0; i < sizeof(ignored) / sizeof(ignored[0]); i++) {
        if (signal(ignored[i], SIG_IGN) == SIG_ERR) {
            return -errno;
        }
    }
    return fd;
}

int glish_poll_fds(int fd1, int fd2, int timeout_ms) {
    struct pollfd pfds[2];
    nfds_t nfds = 0;
    if (fd1 >= 0) {
        pfds[nfds].fd = fd1;
        pfds[nfds].events = POLLIN;
        pfds[nfds].revents = 0;
        nfds++;
    }
    if (fd2 >= 0) {
        pfds[nfds].fd = fd2;
        pfds[nfds].events = POLLIN;
        pfds[nfds].revents = 0;
        nfds++;
    }
    if (nfds == 0) {
        return 0;
    }
    int rc;
    do {
        rc = poll(pfds, nfds, timeout_ms);
    } while (rc < 0 && errno == EINTR);
    if (rc < 0) {
        return -errno;
    }
    if (rc == 0) {
        return 0;
    }
    int mask = 0;
    nfds_t idx = 0;
    if (fd1 >= 0) {
        if (pfds[idx].revents & (POLLIN | POLLHUP | POLLERR)) {
            mask |= 1;
        }
        idx++;
    }
    if (fd2 >= 0) {
        if (pfds[idx].revents & (POLLIN | POLLHUP | POLLERR)) {
            mask |= 2;
        }
    }
    return mask;
}

int glish_signal_drain(uint8_t *buf, int max_bytes) {
    if (g_sig_pipe[0] < 0) {
        return -EINVAL;
    }
    if (!buf || max_bytes <= 0) {
        return 0;
    }
    ssize_t n;
    do {
        n = read(g_sig_pipe[0], buf, (size_t)max_bytes);
    } while (n < 0 && errno == EINTR);
    if (n < 0) {
        if (errno == EAGAIN || errno == EWOULDBLOCK) {
            return 0;
        }
        return -errno;
    }
    return (int)n;
}

int glish_chdir(const char *path) {
    if (!path) {
        return -EINVAL;
    }
    if (chdir(path) < 0) {
        return -errno;
    }
    return 0;
}

int glish_getcwd(char *buf, size_t buflen) {
    if (!buf || buflen == 0) {
        return -EINVAL;
    }
    if (!getcwd(buf, buflen)) {
        return -errno;
    }
    return 0;
}

const char *glish_getenv(const char *name) {
    if (!name) {
        return NULL;
    }
    return getenv(name);
}

int glish_setenv(const char *name, const char *value, int overwrite) {
    if (!name || !value) {
        return -EINVAL;
    }
    if (setenv(name, value, overwrite) < 0) {
        return -errno;
    }
    return 0;
}

int glish_unsetenv(const char *name) {
    if (!name) {
        return -EINVAL;
    }
    if (unsetenv(name) < 0) {
        return -errno;
    }
    return 0;
}

int glish_environ_count(void) {
    if (!environ) {
        return 0;
    }
    int n = 0;
    while (environ[n]) {
        n++;
    }
    return n;
}

const char *glish_environ_at(int index) {
    if (!environ || index < 0) {
        return NULL;
    }
    for (int i = 0; i <= index; i++) {
        if (!environ[i]) {
            return NULL;
        }
        if (i == index) {
            return environ[i];
        }
    }
    return NULL;
}

int glish_strerror(int errnum, char *buf, size_t buflen) {
    if (!buf || buflen == 0) {
        return -EINVAL;
    }
#if defined(__GLIBC__) && defined(_GNU_SOURCE)
    char *msg = strerror_r(errnum, buf, buflen);
    if (msg != buf) {
        strncpy(buf, msg, buflen - 1);
        buf[buflen - 1] = '\0';
    }
#else
    if (strerror_r(errnum, buf, buflen) != 0) {
        snprintf(buf, buflen, "errno %d", errnum);
    }
#endif
    return 0;
}

/* POSIX Extended Regular Expression match: returns 1 on match, 0 on no match, -1 on bad regex. */
int glish_regex_match(const char *pattern, const char *text) {
    if (!pattern || !text) {
        return -1;
    }
    regex_t re;
    if (regcomp(&re, pattern, REG_EXTENDED | REG_NOSUB) != 0) {
        return -1;
    }
    int rc = regexec(&re, text, 0, NULL, 0);
    regfree(&re);
    return (rc == 0) ? 1 : 0;
}
