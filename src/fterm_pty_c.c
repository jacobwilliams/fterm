/*
 * fterm_pty_c.c -- the only C in fterm: three one-line wrappers for what
 * Fortran's C interoperability cannot express. Everything else about the
 * pseudo-terminal (forkpty, exec, read, write, waitpid, kill, and ConPTY on
 * Windows) is in Fortran, in fterm_pty.F90.
 *
 * Why these need C:
 *
 *   ioctl, fcntl   They are variadic: int ioctl(int, unsigned long, ...).
 *                  Fortran (bind(C)) cannot call a variadic function, and
 *                  declaring one with fixed arguments is not merely
 *                  non-standard: on Apple Silicon (arm64 macOS) variadic
 *                  arguments are passed on the stack, not in registers, so
 *                  such a call silently passes garbage. These wrappers have
 *                  fixed arguments.
 *
 *   errno          It is a macro, not a variable: it expands to a call of a
 *                  thread-local accessor whose name differs between C
 *                  libraries (__error() on macOS, __errno_location() on
 *                  glibc).
 *
 * The constants passed in (TIOCSWINSZ, F_SETFL, O_NONBLOCK, ...) are defined
 * per platform in fterm_pty.F90. Windows needs none of this: the file
 * compiles to nothing there.
 *
 * Part of fterm (see fpm.toml for the license).
 */

#ifndef _WIN32

#include <errno.h>
#include <fcntl.h>
#include <sys/ioctl.h>

/* ioctl with one pointer argument (e.g. TIOCSWINSZ and a struct winsize). */
int fterm_ioctl(int fd, unsigned long request, void *arg) { return ioctl(fd, request, arg); }

/* fcntl with one int argument (e.g. F_SETFL and O_NONBLOCK). */
int fterm_fcntl(int fd, int cmd, int arg) { return fcntl(fd, cmd, arg); }

/* The calling thread's errno. */
int fterm_errno(void) { return errno; }

#else

/* (an empty translation unit is not valid ISO C) */
typedef int fterm_pty_c_unused;

#endif
