/* Linked into the development VM. Keep native layouts and asynchronous
 * signal handling on the OS side. No Lisp runs in a signal handler. */
#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdatomic.h>
#include <stdint.h>
#include <string.h>
#include <stdlib.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/un.h>
#include <termios.h>
#include <unistd.h>

int atty_local(int fd, const char *path, int bind_p) {
    struct sockaddr_un addr = { .sun_family = AF_UNIX };
    if (strlen(path) >= sizeof addr.sun_path) { errno = ENAMETOOLONG; return -1; }
    strcpy(addr.sun_path, path);
    return (bind_p ? bind : connect)(fd, (struct sockaddr *)&addr, sizeof addr);
}

int atty_socket(void) { return socket(AF_UNIX, SOCK_STREAM, 0); }

int64_t atty_stat(const char *path, int mode) {
    struct stat s;
    if ((mode ? lstat : stat)(path, &s)) return -1;
    return mode ? s.st_mode : (int64_t)s.st_ino;
}

void *atty_raw(int fd) {
    struct termios *saved = malloc(sizeof *saved);
    if (!saved) return NULL;
    if (tcgetattr(fd, saved)) { free(saved); return NULL; }
    struct termios raw = *saved;
    cfmakeraw(&raw);
    if (tcsetattr(fd, TCSAFLUSH, &raw)) { free(saved); return NULL; }
    return saved;
}

int atty_restore(int fd, void *saved) {
    int rc = tcsetattr(fd, TCSAFLUSH, saved);
    free(saved);
    return rc;
}

_Static_assert(ATOMIC_INT_LOCK_FREE == 2, "signal wakeups require lock-free int");
static _Atomic int wake_fd = -1, pending[NSIG];
static struct sigaction original[NSIG];
static int active[NSIG];

static void notify(int sig) {
    int saved = errno;
    pending[sig] = 1;
    int fd = wake_fd;
    if (fd >= 0) { ssize_t n = write(fd, "s", 1); (void)n; }
    errno = saved;
}

int atty_signal(int sig, int fd) {
    if (sig <= 0 || sig >= NSIG) { errno = EINVAL; return -1; }
    if (fd < 0) {
        if (active[sig] && sigaction(sig, &original[sig], NULL)) return -1;
        pending[sig] = active[sig] = 0;
    } else {
        struct sigaction sa = { .sa_handler = notify };
        sigemptyset(&sa.sa_mask);
        wake_fd = fd;
        if (!active[sig] && sigaction(sig, &sa, &original[sig])) return -1;
        active[sig] = 1;
    }
    return 0;
}

int atty_pending(int sig) { return atomic_exchange(&pending[sig], 0); }

#ifdef __linux__
#include <dirent.h>
#include <stdio.h>

/* Read just the (pgrp, pid) pairs. Constructing a pathname and Lisp
 * character stream for every process dominated idle polling on Miser. */
int atty_groups(int *pairs, int capacity) {
    DIR *dir = opendir("/proc");
    if (!dir) return -1;
    struct dirent *entry;
    int count = 0;
    while ((entry = readdir(dir))) {
        char *end;
        long pid = strtol(entry->d_name, &end, 10);
        if (*end || pid <= 0 || pid > INT32_MAX) continue;
        char path[64], line[1024];
        snprintf(path, sizeof path, "/proc/%ld/stat", pid);
        int fd = open(path, O_RDONLY | O_CLOEXEC);
        if (fd < 0) continue;
        ssize_t n = read(fd, line, sizeof line - 1);
        close(fd);
        if (n <= 0) continue;
        line[n] = 0;
        char *start = strrchr(line, ')');
        int group;
        if (!start || sscanf(start + 1, " %*c %*d %d", &group) != 1) continue;
        if (count < capacity) {
            pairs[2*count] = group;
            pairs[2*count + 1] = (int)pid;
        }
        ++count;
    }
    closedir(dir);
    return count;
}
#endif
