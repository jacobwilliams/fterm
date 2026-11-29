/*
 * fterm_pty_c.c -- the platform calls behind fterm_pty that standard Fortran
 * cannot make: forkpty, ioctl(TIOCSWINSZ), waitpid (Unix) and ConPTY
 * (Windows 10 1809+). Everything else is in Fortran (src/fterm_pty.f90).
 *
 * Interface (plain C types, called through bind(C)):
 *   fterm_pty_spawn       start a program on a new pseudo-terminal
 *   fterm_pty_read        read what is available (non-blocking)
 *   fterm_pty_write       write keys
 *   fterm_pty_resize      set the terminal size
 *   fterm_pty_poll_exit   has the program exited? (non-blocking)
 *   fterm_pty_kill        end the program
 *   fterm_pty_close       end the program, free everything
 *   fterm_pty_notify_handle  what to watch for output: the master descriptor
 *                         (Unix) or an event HANDLE (Windows)
 *   fterm_platform        1 Linux and other Unix, 2 macOS, 3 Windows (the
 *                         widget maps keys and clipboards per platform)
 *
 * Part of fterm (see fpm.toml for the license).
 */

#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

typedef struct fterm_pty fterm_pty;

int fterm_platform(void) {
#if defined(_WIN32)
    return 3;
#elif defined(__APPLE__)
    return 2;
#else
    return 1;
#endif
}

#ifndef _WIN32
/* ===================================================================== Unix */

#if defined(__APPLE__)
#include <util.h>
#elif defined(__FreeBSD__)
#include <libutil.h>
#else
#include <pty.h>
#endif
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <sys/ioctl.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <termios.h>
#include <time.h>
#include <unistd.h>

struct fterm_pty {
    int fd;          /* master side */
    pid_t pid;       /* the child */
    int exited;      /* 1 once waitpid has collected it */
    int status;      /* its exit code (128 + signal if killed) */
};

/* Start `program` (searched in PATH) with `argv` (NULL-terminated, argv[0]
 * included) on a new pseudo-terminal of rows x cols. `envp` (NULL-terminated
 * "NAME=VALUE" strings, or NULL) is added to the environment, after
 * TERM=xterm-256color and COLORTERM=truecolor. `cwd` (or NULL) is the working
 * directory. Returns 0 and sets *pty, or an errno value. */
int fterm_pty_spawn(const char *program, const char *const *argv, const char *const *envp,
                    const char *cwd, int rows, int cols, fterm_pty **pty) {
    struct winsize ws;
    int fd = -1;
    pid_t pid;
    fterm_pty *p;

    *pty = NULL;
    memset(&ws, 0, sizeof ws);
    ws.ws_row = (unsigned short)(rows > 0 ? rows : 24);
    ws.ws_col = (unsigned short)(cols > 0 ? cols : 80);

    p = (fterm_pty *)calloc(1, sizeof *p);
    if (!p) return ENOMEM;

    pid = forkpty(&fd, NULL, NULL, &ws);
    if (pid < 0) {
        int e = errno;
        free(p);
        return e ? e : EAGAIN;
    }
    if (pid == 0) {
        /* the child: only async-signal-safe work until exec, as far as possible */
        long maxfd = sysconf(_SC_OPEN_MAX);
        if (maxfd < 0 || maxfd > 4096) maxfd = 4096;
        for (long i = 3; i < maxfd; i++) close((int)i);
        /* undo signal settings the GUI may have changed */
        signal(SIGINT, SIG_DFL);
        signal(SIGQUIT, SIG_DFL);
        signal(SIGPIPE, SIG_DFL);
        signal(SIGCHLD, SIG_DFL);
        setenv("TERM", "xterm-256color", 1);
        setenv("COLORTERM", "truecolor", 1);
        if (envp) {
            for (const char *const *e = envp; *e; e++) {
                const char *eq = strchr(*e, '=');
                if (!eq) {
                    unsetenv(*e);
                } else {
                    size_t n = (size_t)(eq - *e);
                    char *name = (char *)malloc(n + 1);
                    if (!name) continue;
                    memcpy(name, *e, n);
                    name[n] = '\0';
                    setenv(name, eq + 1, 1);
                    free(name);
                }
            }
        }
        if (cwd && *cwd && chdir(cwd) != 0) {
            /* keep the inherited directory */
        }
        execvp(program, (char *const *)argv);
        _exit(127);
    }

    /* the parent */
    fcntl(fd, F_SETFL, fcntl(fd, F_GETFL) | O_NONBLOCK);
    fcntl(fd, F_SETFD, FD_CLOEXEC);
    p->fd = fd;
    p->pid = pid;
    *pty = p;
    return 0;
}

/* Read up to `size` bytes: the number read, 0 if nothing is available now,
 * -1 if the terminal is closed (the program has exited). */
long fterm_pty_read(fterm_pty *pty, char *buf, long size) {
    ssize_t n;
    if (!pty || pty->fd < 0) return -1;
    do {
        n = read(pty->fd, buf, (size_t)size);
    } while (n < 0 && errno == EINTR);
    if (n > 0) return (long)n;
    if (n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK)) return 0;
    return -1;   /* EOF, or EIO on Linux once the child side is closed */
}

/* Write `size` bytes: the number written (it may be fewer), or -1. */
long fterm_pty_write(fterm_pty *pty, const char *buf, long size) {
    long done = 0;
    int spins = 0;
    if (!pty || pty->fd < 0) return -1;
    while (done < size) {
        ssize_t n = write(pty->fd, buf + done, (size_t)(size - done));
        if (n > 0) {
            done += n;
        } else if (n < 0 && errno == EINTR) {
            continue;
        } else if (n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK)) {
            /* the program is not reading: wait briefly (up to 0.2 s) */
            struct timespec ts = {0, 1000000};
            if (++spins > 200) break;
            nanosleep(&ts, NULL);
        } else {
            return done > 0 ? done : -1;
        }
    }
    return done;
}

/* Set the terminal size (the program gets SIGWINCH). 0 or an errno value. */
int fterm_pty_resize(fterm_pty *pty, int rows, int cols) {
    struct winsize ws;
    if (!pty || pty->fd < 0) return EBADF;
    memset(&ws, 0, sizeof ws);
    ws.ws_row = (unsigned short)rows;
    ws.ws_col = (unsigned short)cols;
    return ioctl(pty->fd, TIOCSWINSZ, &ws) == 0 ? 0 : errno;
}

/* 1 (and *status) if the program has exited, else 0. */
int fterm_pty_poll_exit(fterm_pty *pty, int *status) {
    int st;
    pid_t r;
    if (!pty) return 1;
    if (!pty->exited) {
        do {
            r = waitpid(pty->pid, &st, WNOHANG);
        } while (r < 0 && errno == EINTR);
        if (r == pty->pid) {
            pty->exited = 1;
            if (WIFEXITED(st)) pty->status = WEXITSTATUS(st);
            else if (WIFSIGNALED(st)) pty->status = 128 + WTERMSIG(st);
            else pty->status = -1;
        } else if (r < 0 && errno == ECHILD) {
            pty->exited = 1;   /* collected elsewhere (e.g. a SIGCHLD handler) */
            pty->status = -1;
        }
    }
    if (pty->exited && status) *status = pty->status;
    return pty->exited;
}

/* Hang up the program (SIGHUP to its process group, as when a terminal closes). */
void fterm_pty_kill(fterm_pty *pty) {
    if (!pty || pty->exited) return;
    kill(-pty->pid, SIGHUP);
    kill(pty->pid, SIGHUP);
}

/* End the program if it is still running, and free everything. */
void fterm_pty_close(fterm_pty *pty) {
    int st;
    if (!pty) return;
    if (pty->fd >= 0) close(pty->fd);
    pty->fd = -1;
    if (!fterm_pty_poll_exit(pty, &st)) {
        fterm_pty_kill(pty);
        for (int i = 0; i < 50 && !fterm_pty_poll_exit(pty, &st); i++) {
            struct timespec ts = {0, 2000000};   /* up to 0.1 s for a clean exit */
            nanosleep(&ts, NULL);
        }
        if (!pty->exited) {
            kill(pty->pid, SIGKILL);
            waitpid(pty->pid, &st, 0);
        }
    }
    free(pty);
}

/* The master descriptor, to watch with QSocketNotifier. */
intptr_t fterm_pty_notify_handle(fterm_pty *pty) {
    return pty ? (intptr_t)pty->fd : -1;
}

#else
/* ================================================================== Windows */

#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#include <stdio.h>

/* ConPTY is looked up at run time, so neither new headers nor import
 * libraries are needed (and older Windows fails cleanly). */
typedef void *fterm_hpcon;
typedef HRESULT(WINAPI *create_pc_fn)(COORD, HANDLE, HANDLE, DWORD, fterm_hpcon *);
typedef HRESULT(WINAPI *resize_pc_fn)(fterm_hpcon, COORD);
typedef void(WINAPI *close_pc_fn)(fterm_hpcon);
#ifndef PROC_THREAD_ATTRIBUTE_PSEUDOCONSOLE
#define PROC_THREAD_ATTRIBUTE_PSEUDOCONSOLE 0x00020016
#endif

#define FTERM_READ_BUF 65536

struct fterm_pty {
    fterm_hpcon pc;
    HANDLE in_write;          /* keys -> console */
    HANDLE out_read;          /* console output (overlapped) */
    HANDLE process;
    OVERLAPPED ov;            /* ov.hEvent: watched with QWinEventNotifier */
    int pending;              /* a ReadFile is in progress */
    int broken;               /* the output pipe is closed */
    char buf[FTERM_READ_BUF]; /* completed read not yet returned */
    DWORD have, pos;
    int exited, status;
    close_pc_fn close_pc;
    resize_pc_fn resize_pc;
};

static wchar_t *widen(const char *s) {
    int n;
    wchar_t *w;
    if (!s) return NULL;
    n = MultiByteToWideChar(CP_UTF8, 0, s, -1, NULL, 0);
    w = (wchar_t *)malloc(sizeof(wchar_t) * (size_t)(n > 0 ? n : 1));
    if (!w) return NULL;
    if (n <= 0) w[0] = 0;
    else MultiByteToWideChar(CP_UTF8, 0, s, -1, w, n);
    return w;
}

/* Append one argument to a command line, quoted as CommandLineToArgvW expects. */
static void append_arg(wchar_t **cmd, size_t *len, size_t *cap, const wchar_t *a) {
    size_t need = wcslen(a) * 2 + 4;
    int quote = *a == 0 || wcspbrk(a, L" \t\"") != NULL;
    if (*len + need + 1 > *cap) {
        *cap = (*len + need + 1) * 2;
        *cmd = (wchar_t *)realloc(*cmd, *cap * sizeof(wchar_t));
    }
    if (*len) (*cmd)[(*len)++] = L' ';
    if (!quote) {
        wcscpy(*cmd + *len, a);
        *len += wcslen(a);
        return;
    }
    (*cmd)[(*len)++] = L'"';
    for (const wchar_t *p = a;; p++) {
        size_t bs = 0;
        while (*p == L'\\') {
            p++;
            bs++;
        }
        if (*p == 0) {
            for (size_t i = 0; i < bs * 2; i++) (*cmd)[(*len)++] = L'\\';
            break;
        }
        if (*p == L'"') {
            for (size_t i = 0; i < bs * 2 + 1; i++) (*cmd)[(*len)++] = L'\\';
        } else {
            for (size_t i = 0; i < bs; i++) (*cmd)[(*len)++] = L'\\';
        }
        (*cmd)[(*len)++] = *p;
    }
    (*cmd)[(*len)++] = L'"';
    (*cmd)[*len] = 0;
}

/* The environment block: the current one with TERM, COLORTERM and `envp` set. */
static wchar_t *environment(const char *const *envp) {
    size_t n = 0, k = 0;
    wchar_t *cur, *out, *p;
    const char *extra[3] = {"TERM=xterm-256color", "COLORTERM=truecolor", NULL};
    /* set them in our own environment around building the block: simplest
       correct way to merge (the variables are restored afterwards) */
    struct saved { wchar_t *name, *value; } sv[64];
    int nsv = 0;
    for (int pass = 0; pass < 2; pass++) {
        const char *const *list = pass == 0 ? extra : envp;
        if (!list) continue;
        for (const char *const *e = list; *e && nsv < 64; e++) {
            wchar_t *w = widen(*e), *eq;
            DWORD m;
            if (!w) continue;
            eq = wcschr(w, L'=');
            if (eq) *eq = 0;
            sv[nsv].name = w;
            m = GetEnvironmentVariableW(w, NULL, 0);
            sv[nsv].value = NULL;
            if (m) {
                sv[nsv].value = (wchar_t *)malloc(sizeof(wchar_t) * m);
                if (sv[nsv].value) GetEnvironmentVariableW(w, sv[nsv].value, m);
            }
            nsv++;
            SetEnvironmentVariableW(w, eq ? eq + 1 : NULL);
        }
    }
    cur = GetEnvironmentStringsW();
    for (p = cur; *p; p += wcslen(p) + 1) n += wcslen(p) + 1;
    out = (wchar_t *)malloc(sizeof(wchar_t) * (n + 1));
    if (out) {
        for (p = cur; *p; p += wcslen(p) + 1) {
            wcscpy(out + k, p);
            k += wcslen(p) + 1;
        }
        out[k] = 0;
    }
    FreeEnvironmentStringsW(cur);
    for (int i = nsv - 1; i >= 0; i--) {
        SetEnvironmentVariableW(sv[i].name, sv[i].value);
        free(sv[i].name);
        free(sv[i].value);
    }
    return out;
}

static void start_read(fterm_pty *p) {
    if (p->pending || p->broken || p->have > p->pos) return;
    p->have = p->pos = 0;
    ResetEvent(p->ov.hEvent);
    if (ReadFile(p->out_read, p->buf, FTERM_READ_BUF, NULL, &p->ov)) {
        p->pending = 1;   /* completed at once: the event is set */
    } else if (GetLastError() == ERROR_IO_PENDING) {
        p->pending = 1;
    } else {
        p->broken = 1;
        SetEvent(p->ov.hEvent);   /* wake the reader, which then sees -1 */
    }
}

int fterm_pty_spawn(const char *program, const char *const *argv, const char *const *envp,
                    const char *cwd, int rows, int cols, fterm_pty **pty) {
    HMODULE k32 = GetModuleHandleW(L"kernel32.dll");
    create_pc_fn create_pc = (create_pc_fn)(void (*)(void))GetProcAddress(k32, "CreatePseudoConsole");
    HANDLE in_read = NULL, out_write = NULL;
    wchar_t pipe_name[128], *cmd = NULL, *wcwd = NULL, *env = NULL;
    size_t len = 0, cap = 0;
    STARTUPINFOEXW si;
    PROCESS_INFORMATION pi;
    SIZE_T attr_size = 0;
    COORD size;
    fterm_pty *p;
    static LONG serial;
    int err = 0;

    *pty = NULL;
    if (!create_pc) return ERROR_NOT_SUPPORTED;
    p = (fterm_pty *)calloc(1, sizeof *p);
    if (!p) return ERROR_OUTOFMEMORY;
    p->close_pc = (close_pc_fn)(void (*)(void))GetProcAddress(k32, "ClosePseudoConsole");
    p->resize_pc = (resize_pc_fn)(void (*)(void))GetProcAddress(k32, "ResizePseudoConsole");

    /* input: an anonymous pipe; output: a named pipe, so it can be read overlapped */
    if (!CreatePipe(&in_read, &p->in_write, NULL, 0)) goto fail;
    swprintf(pipe_name, 128, L"\\\\.\\pipe\\fterm-%lu-%ld", GetCurrentProcessId(), InterlockedIncrement(&serial));
    p->out_read = CreateNamedPipeW(pipe_name, PIPE_ACCESS_INBOUND | FILE_FLAG_OVERLAPPED | FILE_FLAG_FIRST_PIPE_INSTANCE,
                                   PIPE_TYPE_BYTE | PIPE_WAIT | PIPE_REJECT_REMOTE_CLIENTS, 1, 0, FTERM_READ_BUF, 0, NULL);
    if (p->out_read == INVALID_HANDLE_VALUE) {
        p->out_read = NULL;
        goto fail;
    }
    out_write = CreateFileW(pipe_name, GENERIC_WRITE, 0, NULL, OPEN_EXISTING, 0, NULL);
    if (out_write == INVALID_HANDLE_VALUE) {
        out_write = NULL;
        goto fail;
    }
    p->ov.hEvent = CreateEventW(NULL, TRUE, FALSE, NULL);
    if (!p->ov.hEvent) goto fail;

    size.X = (SHORT)(cols > 0 ? cols : 80);
    size.Y = (SHORT)(rows > 0 ? rows : 24);
    if (FAILED(create_pc(size, in_read, out_write, 0, &p->pc))) goto fail;
    /* the console has its own handles now */
    CloseHandle(in_read);
    in_read = NULL;
    CloseHandle(out_write);
    out_write = NULL;

    memset(&si, 0, sizeof si);
    si.StartupInfo.cb = sizeof si;
    InitializeProcThreadAttributeList(NULL, 1, 0, &attr_size);
    si.lpAttributeList = (LPPROC_THREAD_ATTRIBUTE_LIST)malloc(attr_size);
    if (!si.lpAttributeList || !InitializeProcThreadAttributeList(si.lpAttributeList, 1, 0, &attr_size)) goto fail;
    if (!UpdateProcThreadAttribute(si.lpAttributeList, 0, PROC_THREAD_ATTRIBUTE_PSEUDOCONSOLE, p->pc, sizeof p->pc,
                                   NULL, NULL))
        goto fail;

    {
        wchar_t *w = widen(program);
        append_arg(&cmd, &len, &cap, w ? w : L"");
        free(w);
        for (const char *const *a = argv && argv[0] ? argv + 1 : argv; a && *a; a++) {
            w = widen(*a);
            append_arg(&cmd, &len, &cap, w ? w : L"");
            free(w);
        }
    }
    wcwd = cwd && *cwd ? widen(cwd) : NULL;
    env = environment(envp);
    memset(&pi, 0, sizeof pi);
    if (!CreateProcessW(NULL, cmd, NULL, NULL, FALSE, EXTENDED_STARTUPINFO_PRESENT | CREATE_UNICODE_ENVIRONMENT, env,
                        wcwd, &si.StartupInfo, &pi)) {
        DeleteProcThreadAttributeList(si.lpAttributeList);
        free(si.lpAttributeList);
        goto fail;
    }
    DeleteProcThreadAttributeList(si.lpAttributeList);
    free(si.lpAttributeList);
    CloseHandle(pi.hThread);
    p->process = pi.hProcess;
    free(cmd);
    free(wcwd);
    free(env);
    start_read(p);
    *pty = p;
    return 0;

fail:
    err = (int)GetLastError();
    if (!err) err = ERROR_GEN_FAILURE;
    if (in_read) CloseHandle(in_read);
    if (out_write) CloseHandle(out_write);
    if (p->pc && p->close_pc) p->close_pc(p->pc);
    if (p->in_write) CloseHandle(p->in_write);
    if (p->out_read) CloseHandle(p->out_read);
    if (p->ov.hEvent) CloseHandle(p->ov.hEvent);
    free(p);
    free(cmd);
    free(wcwd);
    free(env);
    return err;
}

long fterm_pty_read(fterm_pty *p, char *buf, long size) {
    DWORD n = 0, k;
    if (!p) return -1;
    if (p->pending) {
        if (GetOverlappedResult(p->out_read, &p->ov, &n, FALSE)) {
            p->pending = 0;
            p->have = n;
            p->pos = 0;
        } else {
            DWORD e = GetLastError();
            if (e == ERROR_IO_INCOMPLETE || e == ERROR_IO_PENDING) return 0;
            p->pending = 0;
            p->broken = 1;
        }
    }
    if (p->have > p->pos) {
        k = p->have - p->pos;
        if ((long)k > size) k = (DWORD)size;
        memcpy(buf, p->buf + p->pos, k);
        p->pos += k;
        start_read(p);   /* when the buffer is empty: the next read */
        return (long)k;
    }
    if (p->broken) return -1;
    start_read(p);
    return 0;
}

long fterm_pty_write(fterm_pty *p, const char *buf, long size) {
    DWORD n = 0;
    if (!p || !p->in_write) return -1;
    if (!WriteFile(p->in_write, buf, (DWORD)size, &n, NULL)) return -1;
    return (long)n;
}

int fterm_pty_resize(fterm_pty *p, int rows, int cols) {
    COORD size;
    if (!p || !p->pc || !p->resize_pc) return ERROR_INVALID_HANDLE;
    size.X = (SHORT)cols;
    size.Y = (SHORT)rows;
    return SUCCEEDED(p->resize_pc(p->pc, size)) ? 0 : ERROR_GEN_FAILURE;
}

int fterm_pty_poll_exit(fterm_pty *p, int *status) {
    DWORD code;
    if (!p) return 1;
    if (!p->exited && p->process && WaitForSingleObject(p->process, 0) == WAIT_OBJECT_0) {
        p->exited = 1;
        p->status = GetExitCodeProcess(p->process, &code) ? (int)code : -1;
    }
    if (p->exited && status) *status = p->status;
    return p->exited;
}

void fterm_pty_kill(fterm_pty *p) {
    if (!p || p->exited || !p->process) return;
    TerminateProcess(p->process, 1);
}

void fterm_pty_close(fterm_pty *p) {
    if (!p) return;
    if (!fterm_pty_poll_exit(p, NULL)) fterm_pty_kill(p);
    if (p->pc && p->close_pc) p->close_pc(p->pc);   /* breaks the output pipe */
    if (p->pending) {
        CancelIoEx(p->out_read, &p->ov);
        DWORD n;
        GetOverlappedResult(p->out_read, &p->ov, &n, TRUE);
    }
    if (p->in_write) CloseHandle(p->in_write);
    if (p->out_read) CloseHandle(p->out_read);
    if (p->ov.hEvent) CloseHandle(p->ov.hEvent);
    if (p->process) CloseHandle(p->process);
    free(p);
}

/* The overlapped read's event, to watch with QWinEventNotifier. */
intptr_t fterm_pty_notify_handle(fterm_pty *p) {
    return p ? (intptr_t)p->ov.hEvent : 0;
}

#endif
