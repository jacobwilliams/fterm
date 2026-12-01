!> A pseudo-terminal running a program: spawn, read, write, resize, kill, wait.
!>
!> Reading never blocks: watch `notify_handle()` (the master descriptor, for
!> QSocketNotifier, on Unix; an event HANDLE, for QWinEventNotifier, on
!> Windows) and read when it fires.
!>
!> # How it is done, per platform
!>
!> **Unix (Linux, macOS)**: `forkpty` (libutil on Linux, libSystem on macOS)
!> creates the pseudo-terminal and a child process whose standard streams are
!> its slave side; the child `execvp`s the program. The parent keeps the
!> master descriptor, made non-blocking. Resizing is `ioctl(TIOCSWINSZ)`, which
!> also sends the program SIGWINCH; the exit status comes from `waitpid`.
!> All of this is called directly from Fortran through `bind(C)` interfaces,
!> except `ioctl`, `fcntl` and `errno`, which need the three one-line C
!> wrappers in fterm_pty_c.c (see there why).
!>
!> **Windows 10 1809+**: ConPTY. `CreatePseudoConsole` gets an input pipe and
!> an output pipe; the program is started by `CreateProcessW` with the pseudo
!> console as a process attribute. The output pipe is a named pipe opened for
!> overlapped I/O, so it can be read without a thread: a read is always in
!> progress, and its OVERLAPPED event is the notify handle. The ConPTY
!> functions are looked up at run time (GetProcAddress), so older Windows
!> fails cleanly rather than at load time. All of it is Fortran.
!>
!> # Platform constants
!>
!> Fortran cannot read C headers, so the values of the constants used are
!> written out below, for each platform. They are part of each system's
!> binary interface (every compiled program has them built in), so they do
!> not change; but they differ between systems, and between some CPU
!> architectures on Linux. The values here were taken from the headers of
!> macOS (arm64 and x86_64 share them) and of glibc / Linux on x86_64 and
!> aarch64 (asm-generic values). **A new platform needs its own values**:
!> Linux on PowerPC, MIPS, SPARC or Alpha differs (e.g. TIOCSWINSZ, some
!> errno values), and so do the BSDs. A wrong value compiles and fails
!> quietly (a resize that does nothing, a read that blocks); test_pty checks
!> the size and non-blocking reads, so run it on any new platform.
!>
!> The platform is chosen when compiling, from a macro fpm defines per
!> operating system (fpm.toml, [features]): FTERM_LINUX, FTERM_MACOS or
!> FTERM_WINDOWS. (gfortran's preprocessor defines no platform macros of its
!> own: it runs in traditional mode.) Hence the .F90 suffix: the file is
!> preprocessed.

#if !defined(FTERM_LINUX) && !defined(FTERM_MACOS) && !defined(FTERM_WINDOWS)
#error "fterm_pty: define FTERM_LINUX, FTERM_MACOS or FTERM_WINDOWS (fpm.toml does this per OS)"
#endif

module fterm_pty

    use iso_c_binding
    implicit none
    private

    integer, parameter, public :: PTY_READ_SIZE = 65536    !! bytes read at a time

    !> What `platform()` returns.
    integer, parameter, public :: PLATFORM_UNIX = 1, PLATFORM_MACOS = 2, PLATFORM_WINDOWS = 3

#if defined(FTERM_WINDOWS)
    integer, parameter :: THIS_PLATFORM = PLATFORM_WINDOWS
#elif defined(FTERM_MACOS)
    integer, parameter :: THIS_PLATFORM = PLATFORM_MACOS
#else
    integer, parameter :: THIS_PLATFORM = PLATFORM_UNIX
#endif

    public :: platform

#if !defined(FTERM_WINDOWS)
    ! ==================================================================
    ! Unix constants.
    !
    ! name          header            Linux (x86_64, aarch64)   macOS
    ! EINTR         <errno.h>         4                         4
    ! EAGAIN        <errno.h>         11                        35
    ! ECHILD        <errno.h>         10                        10
    ! F_GETFL       <fcntl.h>         3                         3
    ! F_SETFL       <fcntl.h>         4                         4
    ! F_SETFD       <fcntl.h>         2                         2
    ! FD_CLOEXEC    <fcntl.h>         1                         1
    ! O_NONBLOCK    <fcntl.h>         0x800 (octal 04000)       0x4
    ! TIOCSWINSZ    <sys/ioctl.h>     0x5414                    0x80087467
    ! WNOHANG       <sys/wait.h>      1                         1
    ! SIGHUP        <signal.h>        1                         1
    ! SIGINT        <signal.h>        2                         2
    ! SIGQUIT       <signal.h>        3                         3
    ! SIGKILL       <signal.h>        9                         9
    ! SIGPIPE       <signal.h>        13                        13
    ! SIGCHLD       <signal.h>        17                        20
    !
    ! Types: pid_t is int (32 bits) on both; ssize_t and size_t are 64 bits
    ! (both are LP64, so C long); useconds_t is a 32-bit unsigned int.
    ! struct winsize is four unsigned shorts (rows, columns, x and y pixels)
    ! on both. The wait status encoding (see decode_status) is the same.
    integer(c_int), parameter :: EINTR = 4, ECHILD = 10
    integer(c_int), parameter :: F_GETFL = 3, F_SETFL = 4, F_SETFD = 2, FD_CLOEXEC = 1
    integer(c_int), parameter :: WNOHANG = 1
    integer(c_int), parameter :: SIGHUP = 1, SIGINT = 2, SIGQUIT = 3, SIGKILL = 9, SIGPIPE = 13
#if defined(FTERM_MACOS)
    integer(c_int), parameter :: EAGAIN = 35
    integer(c_int), parameter :: O_NONBLOCK = int(z'4', c_int)
    integer(c_long), parameter :: TIOCSWINSZ = int(z'80087467', c_long)
    integer(c_int), parameter :: SIGCHLD = 20
#else
    integer(c_int), parameter :: EAGAIN = 11
    integer(c_int), parameter :: O_NONBLOCK = int(z'800', c_int)
    integer(c_long), parameter :: TIOCSWINSZ = int(z'5414', c_long)
    integer(c_int), parameter :: SIGCHLD = 17
#endif
    !> Descriptors the child closes before exec (it inherits the parent's):
    !> 3 up to this. (A fixed bound needs no sysconf constant; descriptors
    !> above it are rare in a GUI program.)
    integer(c_int), parameter :: CHILD_CLOSE_MAX = 4096

    !> struct winsize (<sys/ioctl.h> / <termios.h>).
    type, bind(C) :: winsize_t
        integer(c_short) :: ws_row = 0, ws_col = 0, ws_xpixel = 0, ws_ypixel = 0
    end type winsize_t

    interface
        ! <pty.h> (Linux, in libutil) / <util.h> (macOS)
        !> forkpty(3): a new pseudo-terminal and a child process on its slave side (pid 0 in the child).
        function c_forkpty(amaster, name, termp, winp) result(pid) bind(C, name='forkpty')
            import :: c_int, c_ptr, winsize_t
            integer(c_int), intent(out) :: amaster   !! the master descriptor
            type(c_ptr), value :: name, termp
                !! the slave's name (null: not wanted) and its termios settings (null: the defaults)
            type(winsize_t), intent(in) :: winp   !! the terminal size
            integer(c_int) :: pid
        end function c_forkpty
        ! <unistd.h>
        !> execvp(3): replace the process with `file`, searched in PATH; returns only on failure.
        function c_execvp(file, argv) result(r) bind(C, name='execvp')
            import :: c_int, c_char, c_ptr
            character(kind=c_char), intent(in) :: file(*)
                !! the program (NUL-terminated), searched in PATH unless it has a slash
            type(c_ptr), intent(in) :: argv(*)   !! the arguments, argv[0] first, ended by a null pointer
            integer(c_int) :: r
        end function c_execvp
        !> _exit(2): end the process at once (no atexit handlers, no buffer flushing: safe in a forked child).
        subroutine c_exit_now(status) bind(C, name='_exit')
            import :: c_int
            integer(c_int), value :: status   !! the exit status
        end subroutine c_exit_now
        !> chdir(2): change the working directory.
        function c_chdir(path) result(r) bind(C, name='chdir')
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: path(*)   !! the directory (NUL-terminated)
            integer(c_int) :: r
        end function c_chdir
        !> close(2): close a file descriptor.
        function c_close(fd) result(r) bind(C, name='close')
            import :: c_int
            integer(c_int), value :: fd   !! the descriptor
            integer(c_int) :: r
        end function c_close
        !> read(2): up to `count` bytes; the number read, 0 at end of file, -1 on error (see fterm_errno).
        function c_read(fd, buf, count) result(n) bind(C, name='read')
            import :: c_int, c_char, c_size_t, c_long
            integer(c_int), value :: fd   !! the descriptor
            character(kind=c_char), intent(out) :: buf(*)   !! receives the bytes
            integer(c_size_t), value :: count   !! the most bytes to read
            integer(c_long) :: n                     !! ssize_t
        end function c_read
        !> write(2): up to `count` bytes; the number written, -1 on error (see fterm_errno).
        function c_write(fd, buf, count) result(n) bind(C, name='write')
            import :: c_int, c_char, c_size_t, c_long
            integer(c_int), value :: fd   !! the descriptor
            character(kind=c_char), intent(in) :: buf(*)   !! the bytes
            integer(c_size_t), value :: count   !! the number of bytes
            integer(c_long) :: n
        end function c_write
        !> usleep(3): sleep for `usec` microseconds.
        function c_usleep(usec) result(r) bind(C, name='usleep')
            import :: c_int
            integer(c_int), value :: usec           !! useconds_t
            integer(c_int) :: r
        end function c_usleep
        ! <sys/wait.h>
        !> waitpid(2): the exit status of child `pid` (with WNOHANG: 0 if it is still running).
        function c_waitpid(pid, status, options) result(r) bind(C, name='waitpid')
            import :: c_int
            integer(c_int), value :: pid, options   !! the child, and options (WNOHANG: do not wait)
            integer(c_int), intent(out) :: status   !! the wait status (see decode_status)
            integer(c_int) :: r
        end function c_waitpid
        ! <unistd.h>
        !> tcgetpgrp(3): the process group in the foreground of terminal `fd`
        !> (here the master side: the same terminal); -1 on error.
        function c_tcgetpgrp(fd) result(pgrp) bind(C, name='tcgetpgrp')
            import :: c_int
            integer(c_int), value :: fd   !! the terminal
            integer(c_int) :: pgrp        !! pid_t
        end function c_tcgetpgrp
        ! <signal.h>
        !> kill(2): send signal `sig` to process `pid` (a negative pid: its process group).
        function c_kill(pid, sig) result(r) bind(C, name='kill')
            import :: c_int
            integer(c_int), value :: pid, sig   !! the process (negative: a process group) and the signal
            integer(c_int) :: r
        end function c_kill
        !> signal(3): set how signal `sig` is handled; returns the previous handler.
        function c_signal(sig, handler) result(old) bind(C, name='signal')
            import :: c_int, c_funptr
            integer(c_int), value :: sig   !! the signal
            type(c_funptr), value :: handler        !! SIG_DFL is a null function pointer
            type(c_funptr) :: old
        end function c_signal
        ! <stdlib.h>
        !> setenv(3): set an environment variable (replacing it if `overwrite` is nonzero).
        function c_setenv(name, value, overwrite) result(r) bind(C, name='setenv')
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: name(*), value(*)   !! the variable's name and value (NUL-terminated)
            integer(c_int), value :: overwrite   !! nonzero: replace an existing value
            integer(c_int) :: r
        end function c_setenv
        !> unsetenv(3): remove an environment variable.
        function c_unsetenv(name) result(r) bind(C, name='unsetenv')
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: name(*)   !! the variable's name (NUL-terminated)
            integer(c_int) :: r
        end function c_unsetenv
        ! fterm_pty_c.c
        !> ioctl(2) with one pointer argument, through the C wrapper in fterm_pty_c.c (ioctl is variadic).
        function fterm_ioctl(fd, request, arg) result(r) bind(C, name='fterm_ioctl')
            import :: c_int, c_long, c_ptr
            integer(c_int), value :: fd   !! the descriptor
            integer(c_long), value :: request        !! unsigned long
            type(c_ptr), value :: arg   !! the request's argument (e.g. a struct winsize)
            integer(c_int) :: r
        end function fterm_ioctl
        !> fcntl(2) with one int argument, through the C wrapper in fterm_pty_c.c (fcntl is variadic).
        function fterm_fcntl(fd, cmd, arg) result(r) bind(C, name='fterm_fcntl')
            import :: c_int
            integer(c_int), value :: fd, cmd, arg   !! the descriptor, the command (F_GETFL, F_SETFL, F_SETFD) and its argument
            integer(c_int) :: r
        end function fterm_fcntl
        !> The calling thread's errno, through the C wrapper in fterm_pty_c.c (errno is a macro).
        function fterm_errno() result(e) bind(C, name='fterm_errno')
            import :: c_int
            integer(c_int) :: e
        end function fterm_errno
    end interface

#else
    ! ==================================================================
    ! Windows constants (<windows.h>; the Win32 API, the same on every
    ! Windows version and on x64 and arm64).
    !
    ! Types (64-bit Windows, LLP64): HANDLE and other pointers are 64 bits
    ! (c_intptr_t here, so INVALID_HANDLE_VALUE = -1 can be compared); DWORD
    ! is a 32-bit unsigned int and BOOL a 32-bit int; HRESULT is 32 bits; a
    ! COORD (two SHORTs) is passed by value, which the x64 and arm64 calling
    ! conventions do exactly as one 32-bit integer X + 65536 Y; strings are
    ! UTF-16 (WCHAR arrays, here c_int16_t), NUL-terminated. There is one
    ! calling convention on x64 and arm64 (WINAPI is the C convention there),
    ! so bind(C) calls Win32 functions directly.
    integer(c_int32_t), parameter :: PIPE_ACCESS_INBOUND = 1
    integer(c_int32_t), parameter :: FILE_FLAG_OVERLAPPED = int(z'40000000', c_int32_t)
    integer(c_int32_t), parameter :: FILE_FLAG_FIRST_PIPE_INSTANCE = int(z'00080000', c_int32_t)
    integer(c_int32_t), parameter :: PIPE_TYPE_BYTE = 0, PIPE_WAIT = 0, PIPE_REJECT_REMOTE_CLIENTS = 8
    integer(c_int32_t), parameter :: GENERIC_WRITE = int(z'40000000', c_int32_t)
    integer(c_int32_t), parameter :: OPEN_EXISTING = 3
    integer(c_intptr_t), parameter :: INVALID_HANDLE_VALUE = -1
    integer(c_int32_t), parameter :: ERROR_IO_INCOMPLETE = 996, ERROR_IO_PENDING = 997
    integer(c_int32_t), parameter :: ERROR_NOT_SUPPORTED = 50, ERROR_GEN_FAILURE = 31
    integer(c_int32_t), parameter :: EXTENDED_STARTUPINFO_PRESENT = int(z'00080000', c_int32_t)
    integer(c_intptr_t), parameter :: PROC_THREAD_ATTRIBUTE_PSEUDOCONSOLE = int(z'00020016', c_intptr_t)
    integer(c_int32_t), parameter :: WAIT_OBJECT_0 = 0
    integer, parameter :: READ_BUF = PTY_READ_SIZE

    !> OVERLAPPED (32 bytes): the read in progress; hEvent is signaled when it completes.
    type, bind(C) :: overlapped_t
        integer(c_intptr_t) :: internal = 0, internal_high = 0
        integer(c_int32_t) :: offset = 0, offset_high = 0
        integer(c_intptr_t) :: event = 0
    end type overlapped_t

    !> STARTUPINFOEXW (112 bytes on 64-bit Windows): STARTUPINFOW and the attribute list.
    type, bind(C) :: startupinfoex_t
        integer(c_int32_t) :: cb = 0
        type(c_ptr) :: reserved = c_null_ptr, desktop = c_null_ptr, title = c_null_ptr
        integer(c_int32_t) :: x = 0, y = 0, x_size = 0, y_size = 0, x_count_chars = 0, y_count_chars = 0, &
                              fill_attribute = 0, flags = 0
        integer(c_int16_t) :: show_window = 0, cb_reserved2 = 0
        type(c_ptr) :: reserved2 = c_null_ptr
        integer(c_intptr_t) :: std_input = 0, std_output = 0, std_error = 0
        type(c_ptr) :: attribute_list = c_null_ptr
    end type startupinfoex_t

    !> PROCESS_INFORMATION (24 bytes).
    type, bind(C) :: process_information_t
        integer(c_intptr_t) :: process = 0, thread = 0
        integer(c_int32_t) :: process_id = 0, thread_id = 0
    end type process_information_t

    !> The Windows side of a pty: on the heap, because the OVERLAPPED and the
    !> buffer of the read in progress must not move.
    type :: win_pty_t
        type(c_ptr) :: pc = c_null_ptr                !! HPCON
        integer(c_intptr_t) :: in_write = 0           !! keys -> console
        integer(c_intptr_t) :: out_read = 0           !! console output (overlapped)
        integer(c_intptr_t) :: process = 0
        type(overlapped_t) :: ov
        logical :: pending = .false.                  !! a ReadFile is in progress
        logical :: broken = .false.                   !! the output pipe is closed
        character(kind=c_char) :: buf(READ_BUF)       !! a completed read not yet returned
        integer :: have = 0, pos = 0
        type(c_funptr) :: resize_pc = c_null_funptr, close_pc = c_null_funptr
    end type win_pty_t

    abstract interface
        ! The ConPTY functions (kernel32, Windows 10 1809+), found with GetProcAddress.
        !> CreatePseudoConsole: a pseudo console of `size` reading `input` and writing `output`.
        function create_pc_fn(size, input, output, flags, pc) result(hr) bind(C)
            import :: c_int32_t, c_intptr_t, c_ptr
            integer(c_int32_t), value :: size        !! COORD
            integer(c_intptr_t), value :: input, output   !! the pipes the console reads keys from and writes output to
            integer(c_int32_t), value :: flags   !! 0
            type(c_ptr), intent(out) :: pc   !! the new pseudo console (HPCON)
            integer(c_int32_t) :: hr
        end function create_pc_fn
        !> ResizePseudoConsole: change a pseudo console's size.
        function resize_pc_fn(pc, size) result(hr) bind(C)
            import :: c_int32_t, c_ptr
            type(c_ptr), value :: pc   !! the pseudo console (HPCON)
            integer(c_int32_t), value :: size   !! the new size, a COORD (columns + 65536 rows)
            integer(c_int32_t) :: hr
        end function resize_pc_fn
        !> ClosePseudoConsole: close a pseudo console (which ends its output).
        subroutine close_pc_fn(pc) bind(C)
            import :: c_ptr
            type(c_ptr), value :: pc   !! the pseudo console (HPCON)
        end subroutine close_pc_fn
    end interface

    interface
        ! kernel32 (<windows.h>)
        !> CreatePipe: an anonymous pipe (read and write handles).
        function CreatePipe(read_pipe, write_pipe, attrs, size) result(ok) bind(C, name='CreatePipe')
            import :: c_intptr_t, c_ptr, c_int32_t, c_int
            integer(c_intptr_t), intent(out) :: read_pipe, write_pipe   !! the read and write ends
            type(c_ptr), value :: attrs   !! security attributes (null: not inherited)
            integer(c_int32_t), value :: size   !! the buffer size (0: the default)
            integer(c_int) :: ok
        end function CreatePipe
        !> CreateNamedPipeW: the server end of a named pipe (here inbound and overlapped).
        function CreateNamedPipeW(name, open_mode, pipe_mode, max_instances, out_size, in_size, timeout, attrs) &
            result(h) bind(C, name='CreateNamedPipeW')
            import :: c_int16_t, c_int32_t, c_ptr, c_intptr_t
            integer(c_int16_t), intent(in) :: name(*)   !! the pipe's name, \\.\pipe\..., UTF-16
            integer(c_int32_t), value :: open_mode, pipe_mode, max_instances, out_size, in_size, timeout
                !! PIPE_ACCESS_* and FILE_FLAG_* flags, PIPE_* flags, instances, buffer sizes, default timeout
            type(c_ptr), value :: attrs   !! security attributes (null: the defaults)
            integer(c_intptr_t) :: h
        end function CreateNamedPipeW
        !> CreateFileW: open a file or device (here the client end of the named pipe).
        function CreateFileW(name, access, share, attrs, disposition, flags, template) result(h) &
            bind(C, name='CreateFileW')
            import :: c_int16_t, c_int32_t, c_ptr, c_intptr_t
            integer(c_int16_t), intent(in) :: name(*)   !! the file or pipe name, UTF-16
            integer(c_int32_t), value :: access, share   !! GENERIC_* access and FILE_SHARE_* sharing
            type(c_ptr), value :: attrs   !! security attributes (null: the defaults)
            integer(c_int32_t), value :: disposition, flags   !! OPEN_EXISTING etc., and FILE_FLAG_* / attributes
            integer(c_intptr_t), value :: template   !! a template file (0: none)
            integer(c_intptr_t) :: h
        end function CreateFileW
        !> CreateEventW: an event object (here the OVERLAPPED read's event).
        function CreateEventW(attrs, manual_reset, initial_state, name) result(h) bind(C, name='CreateEventW')
            import :: c_ptr, c_int, c_intptr_t
            type(c_ptr), value :: attrs   !! security attributes (null: the defaults)
            integer(c_int), value :: manual_reset, initial_state
                !! nonzero: reset only by ResetEvent; nonzero: signaled at first
            type(c_ptr), value :: name   !! the event's name (null: unnamed)
            integer(c_intptr_t) :: h
        end function CreateEventW
        !> ReadFile: start (overlapped) or do a read; nonzero if it completed at once.
        function ReadFile(h, buf, n, nread, ov) result(ok) bind(C, name='ReadFile')
            import :: c_intptr_t, c_ptr, c_int32_t, c_int
            integer(c_intptr_t), value :: h   !! the handle (here the output pipe)
            type(c_ptr), value :: buf   !! receives the bytes (must stay in place until an overlapped read completes)
            integer(c_int32_t), value :: n   !! the most bytes to read
            type(c_ptr), value :: nread   !! receives the count (null for overlapped reads)
            type(c_ptr), value :: ov   !! the OVERLAPPED (null: a synchronous read)
            integer(c_int) :: ok
        end function ReadFile
        !> WriteFile: write bytes to a handle (here the console's input pipe).
        function WriteFile(h, buf, n, written, ov) result(ok) bind(C, name='WriteFile')
            import :: c_intptr_t, c_char, c_int32_t, c_ptr, c_int
            integer(c_intptr_t), value :: h   !! the handle (here the input pipe)
            character(kind=c_char), intent(in) :: buf(*)   !! the bytes
            integer(c_int32_t), value :: n   !! the number of bytes
            integer(c_int32_t), intent(out) :: written   !! the number written
            type(c_ptr), value :: ov   !! the OVERLAPPED (null: a synchronous write)
            integer(c_int) :: ok
        end function WriteFile
        !> GetOverlappedResult: the result of an overlapped read (`wait` = 0: do not wait for it).
        function GetOverlappedResult(h, ov, n, wait) result(ok) bind(C, name='GetOverlappedResult')
            import :: c_intptr_t, c_ptr, c_int32_t, c_int
            integer(c_intptr_t), value :: h   !! the handle the operation is on
            type(c_ptr), value :: ov   !! the operation's OVERLAPPED
            integer(c_int32_t), intent(out) :: n   !! the bytes transferred
            integer(c_int), value :: wait   !! nonzero: wait for the operation to complete
            integer(c_int) :: ok
        end function GetOverlappedResult
        !> CancelIoEx: cancel an overlapped operation in progress.
        function CancelIoEx(h, ov) result(ok) bind(C, name='CancelIoEx')
            import :: c_intptr_t, c_ptr, c_int
            integer(c_intptr_t), value :: h   !! the handle
            type(c_ptr), value :: ov   !! the operation to cancel (its OVERLAPPED)
            integer(c_int) :: ok
        end function CancelIoEx
        !> ResetEvent: set an event to non-signaled.
        function ResetEvent(h) result(ok) bind(C, name='ResetEvent')
            import :: c_intptr_t, c_int
            integer(c_intptr_t), value :: h   !! the event
            integer(c_int) :: ok
        end function ResetEvent
        !> SetEvent: set an event to signaled.
        function SetEvent(h) result(ok) bind(C, name='SetEvent')
            import :: c_intptr_t, c_int
            integer(c_intptr_t), value :: h   !! the event
            integer(c_int) :: ok
        end function SetEvent
        !> CloseHandle: close a handle.
        function CloseHandle(h) result(ok) bind(C, name='CloseHandle')
            import :: c_intptr_t, c_int
            integer(c_intptr_t), value :: h   !! the handle
            integer(c_int) :: ok
        end function CloseHandle
        !> GetLastError: the calling thread's last Win32 error code.
        function GetLastError() result(e) bind(C, name='GetLastError')
            import :: c_int32_t
            integer(c_int32_t) :: e
        end function GetLastError
        !> InitializeProcThreadAttributeList: prepare an attribute list (or, with a null list, tell its size).
        function InitializeProcThreadAttributeList(list, count, flags, size) result(ok) &
            bind(C, name='InitializeProcThreadAttributeList')
            import :: c_ptr, c_int32_t, c_size_t, c_int
            type(c_ptr), value :: list   !! the list (null: only tell its size)
            integer(c_int32_t), value :: count, flags   !! the number of attributes, and 0
            integer(c_size_t), intent(inout) :: size   !! the list's size in bytes (in: available; out: needed)
            integer(c_int) :: ok
        end function InitializeProcThreadAttributeList
        !> UpdateProcThreadAttribute: set an attribute in a list (here the pseudo console).
        function UpdateProcThreadAttribute(list, flags, attribute, value, size, previous, return_size) result(ok) &
            bind(C, name='UpdateProcThreadAttribute')
            import :: c_ptr, c_int32_t, c_intptr_t, c_size_t, c_int
            type(c_ptr), value :: list   !! the attribute list
            integer(c_int32_t), value :: flags   !! 0
            integer(c_intptr_t), value :: attribute   !! which attribute (PROC_THREAD_ATTRIBUTE_PSEUDOCONSOLE)
            type(c_ptr), value :: value   !! its value (for the pseudo console: the HPCON itself)
            integer(c_size_t), value :: size   !! the value's size in bytes
            type(c_ptr), value :: previous, return_size   !! reserved: null
            integer(c_int) :: ok
        end function UpdateProcThreadAttribute
        !> DeleteProcThreadAttributeList: release an attribute list.
        subroutine DeleteProcThreadAttributeList(list) bind(C, name='DeleteProcThreadAttributeList')
            import :: c_ptr
            type(c_ptr), value :: list   !! the attribute list
        end subroutine DeleteProcThreadAttributeList
        !> CreateProcessW: start a process (here with STARTUPINFOEXW and the pseudo console attribute).
        function CreateProcessW(application, command_line, process_attrs, thread_attrs, inherit, flags, &
                                environment, directory, startup, info) result(ok) bind(C, name='CreateProcessW')
            import :: c_ptr, c_int16_t, c_int, c_int32_t, startupinfoex_t, process_information_t
            type(c_ptr), value :: application   !! the program (null: the first word of the command line)
            integer(c_int16_t), intent(inout) :: command_line(*)   !! (CreateProcessW may modify it)
            type(c_ptr), value :: process_attrs, thread_attrs   !! security attributes (null: the defaults)
            integer(c_int), value :: inherit   !! nonzero: inherit inheritable handles
            integer(c_int32_t), value :: flags   !! creation flags (EXTENDED_STARTUPINFO_PRESENT)
            type(c_ptr), value :: environment, directory
                !! the environment block (null: this process's) and the working directory (null: this one's)
            type(startupinfoex_t), intent(inout) :: startup   !! STARTUPINFOEXW, with the attribute list
            type(process_information_t), intent(out) :: info   !! the new process's and thread's handles and ids
            integer(c_int) :: ok
        end function CreateProcessW
        !> WaitForSingleObject: wait up to `ms` milliseconds for a handle (WAIT_OBJECT_0: signaled).
        function WaitForSingleObject(h, ms) result(r) bind(C, name='WaitForSingleObject')
            import :: c_intptr_t, c_int32_t
            integer(c_intptr_t), value :: h   !! the handle to wait for
            integer(c_int32_t), value :: ms   !! the longest wait in milliseconds (0: just check)
            integer(c_int32_t) :: r
        end function WaitForSingleObject
        !> GetExitCodeProcess: a process's exit code.
        function GetExitCodeProcess(h, code) result(ok) bind(C, name='GetExitCodeProcess')
            import :: c_intptr_t, c_int32_t, c_int
            integer(c_intptr_t), value :: h   !! the process
            integer(c_int32_t), intent(out) :: code   !! its exit code (STILL_ACTIVE while it runs)
            integer(c_int) :: ok
        end function GetExitCodeProcess
        !> TerminateProcess: end a process with exit code `code`.
        function TerminateProcess(h, code) result(ok) bind(C, name='TerminateProcess')
            import :: c_intptr_t, c_int32_t, c_int
            integer(c_intptr_t), value :: h   !! the process
            integer(c_int32_t), value :: code   !! its exit code
            integer(c_int) :: ok
        end function TerminateProcess
        !> GetModuleHandleW: the handle of a loaded DLL (here kernel32).
        function GetModuleHandleW(name) result(h) bind(C, name='GetModuleHandleW')
            import :: c_int16_t, c_intptr_t
            integer(c_int16_t), intent(in) :: name(*)   !! the DLL's name, UTF-16
            integer(c_intptr_t) :: h
        end function GetModuleHandleW
        !> GetProcAddress: the address of a function exported by a DLL (null if it has none).
        function GetProcAddress(module, name) result(f) bind(C, name='GetProcAddress')
            import :: c_intptr_t, c_char, c_funptr
            integer(c_intptr_t), value :: module   !! the DLL (from GetModuleHandleW)
            character(kind=c_char), intent(in) :: name(*)   !! the function's name (NUL-terminated, not UTF-16)
            type(c_funptr) :: f
        end function GetProcAddress
        !> GetCurrentProcessId: this process's id.
        function GetCurrentProcessId() result(id) bind(C, name='GetCurrentProcessId')
            import :: c_int32_t
            integer(c_int32_t) :: id
        end function GetCurrentProcessId
        !> GetEnvironmentVariableW: a variable's value; its length, 0 if it is not set.
        function GetEnvironmentVariableW(name, buf, size) result(n) bind(C, name='GetEnvironmentVariableW')
            import :: c_int16_t, c_int32_t
            integer(c_int16_t), intent(in) :: name(*)   !! the variable's name, UTF-16
            integer(c_int16_t), intent(out) :: buf(*)   !! receives the value, UTF-16
            integer(c_int32_t), value :: size   !! the size of buf, in UTF-16 units
            integer(c_int32_t) :: n
        end function GetEnvironmentVariableW
        !> SetEnvironmentVariableW: set a variable in this process (a null value removes it).
        function SetEnvironmentVariableW(name, value) result(ok) bind(C, name='SetEnvironmentVariableW')
            import :: c_int16_t, c_ptr, c_int
            integer(c_int16_t), intent(in) :: name(*)   !! the variable's name, UTF-16
            type(c_ptr), value :: value            !! NULL deletes the variable
            integer(c_int) :: ok
        end function SetEnvironmentVariableW
    end interface
#endif

    !> A program on a pseudo-terminal.
    type, public :: pty_t
        logical :: closed = .false.      !! the output has ended
        logical :: exited = .false.      !! the program has exited (see `exit_status`)
        integer :: exit_status = 0
#if defined(FTERM_WINDOWS)
        type(win_pty_t), pointer :: win => null()
#else
        integer(c_int) :: fd = -1        !! the master side
        integer(c_int) :: pid = 0        !! the child
#endif
    contains
        procedure :: spawn => pty_spawn
        procedure :: read => pty_read
        procedure :: write => pty_write
        procedure :: resize => pty_resize
        procedure :: poll_exit => pty_poll_exit
        procedure :: kill => pty_kill
        procedure :: close => pty_close
        procedure :: notify_handle => pty_notify_handle
        procedure :: is_open => pty_is_open
        procedure :: busy => pty_busy
    end type pty_t

    !> A NUL-terminated C string (a target for C pointers).
    type :: cstring
        character(kind=c_char), allocatable :: s(:)
    end type cstring

    !> An environment variable to restore after starting the program.
    type :: saved_var
        character(len=:), allocatable :: name, value
        logical :: existed = .false.
    end type saved_var

contains

    !> The platform: PLATFORM_UNIX (Linux and others), PLATFORM_MACOS or PLATFORM_WINDOWS.
    pure integer function platform()
        platform = THIS_PLATFORM
    end function platform

    !> A NUL-terminated C copy of a Fortran string.
    subroutine to_c(str, cs)
        character(len=*), intent(in) :: str   !! the Fortran string
        type(cstring), intent(out) :: cs   !! its NUL-terminated copy
        integer :: i
        allocate(cs%s(len(str) + 1))
        do i = 1, len(str)
            cs%s(i) = str(i:i)
        end do
        cs%s(len(str) + 1) = c_null_char
    end subroutine to_c

    !> The environment for the program: TERM and COLORTERM, then `env`.
    subroutine environment_list(env, names, values, unset)
        character(len=*), intent(in), optional :: env(:)   !! "NAME=VALUE" items ("NAME" alone: remove the variable)
        type(cstring), allocatable, intent(out) :: names(:), values(:)   !! the variables' names and values, as C strings
        logical, allocatable, intent(out) :: unset(:)   !! true where the variable is to be removed
        integer :: i, n, k, eq
        character(len=:), allocatable :: item
        n = 2
        if (present(env)) n = n + size(env)
        allocate(names(n), values(n), unset(n))
        call to_c('TERM', names(1))
        call to_c('xterm-256color', values(1))
        call to_c('COLORTERM', names(2))
        call to_c('truecolor', values(2))
        unset = .false.
        k = 2
        if (present(env)) then
            do i = 1, size(env)
                item = trim(env(i))
                k = k + 1
                eq = index(item, '=')
                if (eq == 0) then                ! "NAME" alone: remove NAME
                    call to_c(item, names(k))
                    call to_c('', values(k))
                    unset(k) = .true.
                else
                    call to_c(item(1:eq - 1), names(k))
                    call to_c(item(eq + 1:), values(k))
                end if
            end do
        end if
    end subroutine environment_list

    !> The Fortran string of a C string made by to_c.
    function from_c(cs) result(s)
        type(cstring), intent(in) :: cs   !! a C string made by to_c
        character(len=:), allocatable :: s
        integer :: i
        s = repeat(' ', size(cs%s) - 1)
        do i = 1, size(cs%s) - 1
            s(i:i) = cs%s(i)
        end do
    end function from_c

    !> True while the program's terminal is open (between spawn and close).
    logical function pty_is_open(self)
        class(pty_t), intent(in) :: self   !! the pseudo-terminal
#if defined(FTERM_WINDOWS)
        pty_is_open = associated(self%win)
#else
        pty_is_open = self%fd >= 0
#endif
    end function pty_is_open

    !> True while another program than the one started runs in the
    !> foreground: a shell is running a command, not waiting at its prompt.
    !>
    !> Unix: the program started leads its own process group (forkpty makes
    !> it a session leader); a shell puts each command it runs in a new group
    !> and makes that the terminal's foreground group (job control), and
    !> takes the foreground back when the command ends. So the program is
    !> busy when the foreground group is not its own.
    !>
    !> Windows: ConPTY does not tell; always false.
    logical function pty_busy(self)
        class(pty_t), intent(in) :: self   !! the pseudo-terminal
#if defined(FTERM_WINDOWS)
        pty_busy = .false.
#else
        integer(c_int) :: pgrp
        pty_busy = .false.
        if (self%fd < 0 .or. self%exited) return
        pgrp = c_tcgetpgrp(self%fd)
        pty_busy = pgrp > 0 .and. pgrp /= self%pid
#endif
    end function pty_busy

#if !defined(FTERM_WINDOWS)
    ! ==================================================================
    ! Unix

    !> Start `program` (searched in PATH) with arguments `args` on a new
    !> pseudo-terminal of `rows` x `cols`. `cwd` is the working directory;
    !> `env` holds "NAME=VALUE" items added to the environment (after
    !> TERM=xterm-256color and COLORTERM=truecolor; a "NAME" alone removes
    !> NAME). Items of `args` and `env` are trimmed. `stat` is 0 on success
    !> (otherwise the system's error number) and `errmsg` describes a failure.
    !>
    !> Between fork and exec the child may only make async-signal-safe calls
    !> (the parent is multithreaded: another thread may hold a lock, e.g. in
    !> malloc, that the child would wait for forever). So everything the
    !> child needs is prepared first, and the child does only chdir, close,
    !> signal and execvp: no Fortran allocation, no I/O. The environment is
    !> set in the parent around the fork (and restored after it), rather than
    !> with setenv in the child, which may allocate.
    subroutine pty_spawn(self, program, args, cwd, env, rows, cols, stat, errmsg)
        class(pty_t), intent(inout) :: self   !! the pseudo-terminal
        character(len=*), intent(in) :: program   !! the program to run (searched in PATH on Unix)
        character(len=*), intent(in), optional :: args(:)   !! its arguments (each trimmed)
        character(len=*), intent(in), optional :: cwd   !! its working directory (default: this process's)
        character(len=*), intent(in), optional :: env(:)
            !! "NAME=VALUE" items for its environment ("NAME" alone: remove NAME)
        integer, intent(in), optional :: rows, cols   !! the terminal size (default 24 x 80)
        integer, intent(out), optional :: stat   !! 0 on success, else the system's error number
        character(len=:), allocatable, intent(out), optional :: errmsg   !! what went wrong, on failure
        type(cstring), allocatable, target :: cargs(:)
        type(cstring) :: cprog, ccwd
        type(cstring), allocatable :: names(:), values(:)
        logical, allocatable :: unset(:)
        type(saved_var), allocatable :: saved(:)
        type(c_ptr), allocatable :: argv(:)
        type(winsize_t) :: ws
        integer :: i, nargs, err
        integer(c_int) :: fd, pid, r, flags
        logical :: change_dir

        if (self%is_open()) call self%close()
        self%closed = .false.
        self%exited = .false.
        self%exit_status = 0
        if (present(stat)) stat = 0

        ! ---- everything the child needs, before the fork
        nargs = 0
        if (present(args)) nargs = size(args)
        call to_c(program, cprog)
        allocate(cargs(nargs + 1), argv(nargs + 2))
        call to_c(program, cargs(1))                  ! argv[0]
        argv(1) = c_loc(cargs(1)%s)
        do i = 1, nargs
            call to_c(trim(args(i)), cargs(i + 1))
            argv(i + 1) = c_loc(cargs(i + 1)%s)
        end do
        argv(nargs + 2) = c_null_ptr
        change_dir = .false.
        if (present(cwd)) change_dir = len_trim(cwd) > 0
        if (change_dir) then
            call to_c(trim(cwd), ccwd)
        else
            call to_c('', ccwd)
        end if
        ws%ws_row = int(24, c_short)
        ws%ws_col = int(80, c_short)
        if (present(rows)) ws%ws_row = int(max(1, rows), c_short)
        if (present(cols)) ws%ws_col = int(max(1, cols), c_short)

        ! ---- the environment, set in the parent around the fork
        call environment_list(env, names, values, unset)
        allocate(saved(size(names)))
        do i = 1, size(names)
            call save_var(from_c(names(i)), saved(i))
            if (unset(i)) then
                r = c_unsetenv(names(i)%s)
            else
                r = c_setenv(names(i)%s, values(i)%s, 1_c_int)
            end if
        end do

        pid = c_forkpty(fd, c_null_ptr, c_null_ptr, ws)

        if (pid == 0) then
            ! ---- the child: async-signal-safe calls only, then exec
            if (change_dir) r = c_chdir(ccwd%s)          ! (on failure: keep the inherited directory)
            do fd = 3, CHILD_CLOSE_MAX - 1
                r = c_close(fd)
            end do
            ! undo signal settings the GUI may have changed (SIG_DFL = null)
            call reset_signal(SIGINT)
            call reset_signal(SIGQUIT)
            call reset_signal(SIGPIPE)
            call reset_signal(SIGCHLD)
            r = c_execvp(cprog%s, argv)
            call c_exit_now(127_c_int)                 ! exec failed (the shell convention)
        end if

        ! ---- the parent
        err = 0
        if (pid < 0) err = int(fterm_errno())
        do i = size(saved), 1, -1
            call restore_var(saved(i))
        end do
        if (pid < 0) then
            if (present(stat)) stat = max(1, err)
            if (present(errmsg)) errmsg = 'could not start '//program//' (forkpty failed)'
            return
        end if
        flags = fterm_fcntl(fd, F_GETFL, 0_c_int)
        r = fterm_fcntl(fd, F_SETFL, ior(flags, O_NONBLOCK))   ! reads never block
        r = fterm_fcntl(fd, F_SETFD, FD_CLOEXEC)              ! not inherited by other children
        self%fd = fd
        self%pid = pid
    contains
        !> Restore a signal's default handling (SIG_DFL) in the child.
        subroutine reset_signal(sig)
            integer(c_int), intent(in) :: sig   !! the signal
            type(c_funptr) :: old
            old = c_signal(sig, c_null_funptr)
        end subroutine reset_signal
    end subroutine pty_spawn

    !> Remember an environment variable (to restore it).
    subroutine save_var(name, v)
        character(len=*), intent(in) :: name   !! the variable's name
        type(saved_var), intent(out) :: v   !! its name, and its value if it is set
        integer :: n, st
        v%name = name
        call get_environment_variable(name, length=n, status=st)
        v%existed = st == 0
        if (v%existed) then
            allocate(character(len=n) :: v%value)
            call get_environment_variable(name, v%value)
        end if
    end subroutine save_var

    !> Put an environment variable back as save_var found it.
    subroutine restore_var(v)
        type(saved_var), intent(in) :: v   !! what save_var saved
        type(cstring) :: cn, cv
        integer(c_int) :: r
        call to_c(v%name, cn)
        if (v%existed) then
            call to_c(v%value, cv)
            r = c_setenv(cn%s, cv%s, 1_c_int)
        else
            r = c_unsetenv(cn%s)
        end if
    end subroutine restore_var

    !> Read what is available (without waiting): the bytes read, '' if there
    !> are none now. When the output has ended, `closed` becomes true.
    function pty_read(self, max_bytes) result(s)
        class(pty_t), intent(inout) :: self   !! the pseudo-terminal
        integer, intent(in), optional :: max_bytes   !! the most bytes to return (default PTY_READ_SIZE)
        character(len=:), allocatable :: s
        character(kind=c_char), allocatable :: buf(:)
        integer(c_long) :: n
        integer :: m, i
        s = ''
        if (.not. self%is_open() .or. self%closed) return
        m = PTY_READ_SIZE
        if (present(max_bytes)) m = max(1, max_bytes)
        allocate(buf(m))
        do
            n = c_read(self%fd, buf, int(m, c_size_t))
            if (n >= 0) exit
            if (fterm_errno() /= EINTR) exit
        end do
        if (n < 0) then
            if (fterm_errno() == EAGAIN) return      ! nothing now
            self%closed = .true.                    ! EIO on Linux once the child side has closed
            return
        end if
        if (n == 0) then                            ! end of file (macOS)
            self%closed = .true.
            return
        end if
        s = repeat(' ', int(n))
        do i = 1, int(n)
            s(i:i) = buf(i)
        end do
    end function pty_read

    !> Send bytes to the program (keys, pasted text, replies to queries),
    !> without waiting: returns the number written, which is fewer (maybe 0)
    !> when the terminal's input buffer is full, or -1 on failure.
    !>
    !> It must not wait for the program to read: a program that is blocked
    !> writing its output (because the terminal is not reading it) does not
    !> read its input either, so waiting here would deadlock. The caller
    !> keeps what was not written and sends it later (session_t queues it).
    integer function pty_write(self, bytes) result(done)
        class(pty_t), intent(inout) :: self   !! the pseudo-terminal
        character(len=*), intent(in) :: bytes   !! the bytes to send
        character(kind=c_char), allocatable :: buf(:)
        integer(c_long) :: n
        integer :: i
        done = -1
        if (.not. self%is_open()) return
        done = 0
        if (len(bytes) == 0) return
        allocate(buf(len(bytes)))
        do i = 1, len(bytes)
            buf(i) = bytes(i:i)
        end do
        do while (done < len(bytes))
            n = c_write(self%fd, buf(done + 1:), int(len(bytes) - done, c_size_t))
            if (n > 0) then
                done = done + int(n)
            else if (n < 0 .and. fterm_errno() == EINTR) then
                cycle
            else if (n < 0 .and. fterm_errno() == EAGAIN) then
                exit                                ! full: the rest later
            else
                if (done == 0) done = -1
                exit
            end if
        end do
    end function pty_write

    !> Tell the program the terminal's new size (it gets SIGWINCH).
    subroutine pty_resize(self, rows, cols)
        class(pty_t), intent(inout) :: self   !! the pseudo-terminal
        integer, intent(in) :: rows, cols   !! the new size
        type(winsize_t), target :: ws
        integer(c_int) :: r
        if (.not. self%is_open()) return
        ws%ws_row = int(max(1, rows), c_short)
        ws%ws_col = int(max(1, cols), c_short)
        r = fterm_ioctl(self%fd, TIOCSWINSZ, c_loc(ws))
    end subroutine pty_resize

    !> The exit code in a wait status (<sys/wait.h>, the same on Linux and
    !> macOS): the low 7 bits are 0 for a normal exit (code in bits 8..15),
    !> else the signal (0x7f marks a stopped child). Signals give 128 + signal.
    pure integer function decode_status(st)
        integer(c_int), intent(in) :: st   !! the terminal's state
        integer :: low
        low = iand(int(st), 127)
        if (low == 0) then
            decode_status = iand(ishft(int(st), -8), 255)       ! WIFEXITED, WEXITSTATUS
        else if (low /= 127) then
            decode_status = 128 + low                            ! WIFSIGNALED, WTERMSIG
        else
            decode_status = -1
        end if
    end function decode_status

    !> True once the program has exited; its exit code is then in `exit_status`
    !> (128 + the signal number if a signal ended it).
    logical function pty_poll_exit(self)
        class(pty_t), intent(inout) :: self   !! the pseudo-terminal
        integer(c_int) :: st, r
        if (.not. self%exited .and. self%pid > 0) then
            do
                r = c_waitpid(self%pid, st, WNOHANG)
                if (r >= 0) exit
                if (fterm_errno() /= EINTR) exit
            end do
            if (r == self%pid) then
                self%exited = .true.
                self%exit_status = decode_status(st)
            else if (r < 0) then
                if (fterm_errno() == ECHILD) then          ! collected elsewhere (a SIGCHLD handler)
                    self%exited = .true.
                    self%exit_status = -1
                end if
            end if
        end if
        pty_poll_exit = self%exited
    end function pty_poll_exit

    !> Hang up the program: SIGHUP to its process group and to it, as when a
    !> terminal window closes.
    subroutine pty_kill(self)
        class(pty_t), intent(inout) :: self   !! the pseudo-terminal
        integer(c_int) :: r
        if (.not. self%is_open() .or. self%exited .or. self%pid <= 0) return
        r = c_kill(-self%pid, SIGHUP)
        r = c_kill(self%pid, SIGHUP)
    end subroutine pty_kill

    !> End the program if it still runs (SIGHUP, then SIGKILL after 0.1 s),
    !> and release the terminal.
    subroutine pty_close(self)
        class(pty_t), intent(inout) :: self   !! the pseudo-terminal
        integer :: i
        integer(c_int) :: r, st
        if (.not. self%is_open()) return
        r = c_close(self%fd)
        self%fd = -1
        self%closed = .true.
        if (self%pid <= 0) return
        if (.not. self%poll_exit()) then
            r = c_kill(-self%pid, SIGHUP)
            r = c_kill(self%pid, SIGHUP)
            do i = 1, 50
                if (self%poll_exit()) exit
                r = c_usleep(2000_c_int)
            end do
            if (.not. self%exited) then
                r = c_kill(self%pid, SIGKILL)
                r = c_waitpid(self%pid, st, 0_c_int)
                self%exited = .true.
                self%exit_status = 128 + SIGKILL
            end if
        end if
    end subroutine pty_close

    !> The master descriptor, to watch with QSocketNotifier; -1 if not open.
    integer(c_intptr_t) function pty_notify_handle(self)
        class(pty_t), intent(in) :: self   !! the pseudo-terminal
        pty_notify_handle = int(self%fd, c_intptr_t)
    end function pty_notify_handle

#else
    ! ==================================================================
    ! Windows (ConPTY)

    !> UTF-16 (NUL-terminated) from UTF-8.
    function wide(s) result(w)
        character(len=*), intent(in) :: s   !! UTF-8 text
        integer(c_int16_t), allocatable :: w(:)
        integer :: i, n, b, cp, need
        allocate(w(2 * len(s) + 1))
        n = 0
        i = 1
        do while (i <= len(s))
            b = iachar(s(i:i))
            if (b < 128) then
                cp = b
                need = 0
            else if (b >= 240) then
                cp = iand(b, 7)
                need = 3
            else if (b >= 224) then
                cp = iand(b, 15)
                need = 2
            else if (b >= 192) then
                cp = iand(b, 31)
                need = 1
            else
                cp = 65533
                need = 0
            end if
            do while (need > 0 .and. i < len(s))
                i = i + 1
                cp = ior(ishft(cp, 6), iand(iachar(s(i:i)), 63))
                need = need - 1
            end do
            if (cp >= 65536) then                      ! a surrogate pair
                cp = cp - 65536
                call put(55296 + ishft(cp, -10))
                call put(56320 + iand(cp, 1023))
            else
                call put(cp)
            end if
            i = i + 1
        end do
        w = [w(1:n), 0_c_int16_t]
    contains
        !> Append one UTF-16 code unit.
        subroutine put(u)
            integer, intent(in) :: u   !! a UTF-16 code unit, 0..65535
            n = n + 1
            if (u >= 32768) then
                w(n) = int(u - 65536, c_int16_t)
            else
                w(n) = int(u, c_int16_t)
            end if
        end subroutine put
    end function wide

    !> Append an argument to a command line, quoted as CommandLineToArgvW and
    !> the C runtime parse it: in double quotes if it has blanks or quotes,
    !> with backslashes doubled before a quote and quotes escaped.
    subroutine append_arg(cmd, a)
        character(len=:), allocatable, intent(inout) :: cmd   !! the command line so far
        character(len=*), intent(in) :: a   !! the argument to add
        integer :: i, bs
        if (len(cmd) > 0) cmd = cmd // ' '
        if (len(a) > 0 .and. scan(a, ' '//achar(9)//'"') == 0) then
            cmd = cmd // a
            return
        end if
        cmd = cmd // '"'
        bs = 0
        do i = 1, len(a)
            if (a(i:i) == '\') then
                bs = bs + 1
            else if (a(i:i) == '"') then
                cmd = cmd // repeat('\', 2 * bs + 1) // '"'
                bs = 0
            else
                cmd = cmd // repeat('\', bs) // a(i:i)
                bs = 0
            end if
        end do
        cmd = cmd // repeat('\', 2 * bs) // '"'
    end subroutine append_arg

    !> COORD{X = cols, Y = rows}, as the 32-bit integer it is passed as.
    pure integer(c_int32_t) function coord(rows, cols)
        integer, intent(in) :: rows, cols   !! the size
        coord = int(max(1, min(cols, 32767)), c_int32_t) + 65536_c_int32_t * int(max(1, min(rows, 32767)), c_int32_t)
    end function coord

    !> Start `program` with arguments `args` on a new pseudo console of
    !> `rows` x `cols` (see the Unix version for the arguments). The
    !> environment (TERM, COLORTERM, `env`) is set in this process around
    !> CreateProcessW, which copies it, and restored after.
    subroutine pty_spawn(self, program, args, cwd, env, rows, cols, stat, errmsg)
        class(pty_t), intent(inout) :: self   !! the pseudo-terminal
        character(len=*), intent(in) :: program   !! the program to run (searched in PATH on Unix)
        character(len=*), intent(in), optional :: args(:)   !! its arguments (each trimmed)
        character(len=*), intent(in), optional :: cwd   !! its working directory (default: this process's)
        character(len=*), intent(in), optional :: env(:)
            !! "NAME=VALUE" items for its environment ("NAME" alone: remove NAME)
        integer, intent(in), optional :: rows, cols   !! the terminal size (default 24 x 80)
        integer, intent(out), optional :: stat   !! 0 on success, else the system's error number
        character(len=:), allocatable, intent(out), optional :: errmsg   !! what went wrong, on failure
        type(win_pty_t), pointer :: w
        procedure(create_pc_fn), pointer :: create_pc
        type(c_funptr) :: f
        integer(c_intptr_t) :: k32, in_read, out_write
        integer(c_int16_t), allocatable :: pipe_name(:), cmdline(:)
        integer(c_int16_t), allocatable, target :: wcwd(:), wvalue(:)
        integer(c_int8_t), allocatable, target :: attrs(:)
        type(cstring), allocatable :: names(:), values(:)
        logical, allocatable :: unset(:)
        integer(c_int16_t), allocatable :: old_values(:, :)
        integer(c_int32_t), allocatable :: old_len(:)
        type(startupinfoex_t) :: si
        type(process_information_t) :: pi
        integer(c_size_t) :: attr_size
        integer(c_int32_t) :: hr, err
        integer(c_int) :: ok
        character(len=:), allocatable :: cmd
        character(len=32) :: buf
        integer :: i, r, c
        integer, save :: serial = 0
        type(c_ptr) :: cwd_ptr

        if (self%is_open()) call self%close()
        self%closed = .false.
        self%exited = .false.
        self%exit_status = 0
        if (present(stat)) stat = 0
        r = 24
        c = 80
        if (present(rows)) r = rows
        if (present(cols)) c = cols
        in_read = 0
        out_write = 0

        k32 = GetModuleHandleW(wide('kernel32.dll'))
        f = GetProcAddress(k32, 'CreatePseudoConsole'//c_null_char)
        if (.not. c_associated(f)) then
            call fail(ERROR_NOT_SUPPORTED, 'ConPTY needs Windows 10 1809 or later')
            return
        end if
        call c_f_procpointer(f, create_pc)
        allocate(w)
        w%resize_pc = GetProcAddress(k32, 'ResizePseudoConsole'//c_null_char)
        w%close_pc = GetProcAddress(k32, 'ClosePseudoConsole'//c_null_char)

        ! input: an anonymous pipe; output: a named pipe, to be read overlapped
        if (CreatePipe(in_read, w%in_write, c_null_ptr, 0_c_int32_t) == 0) then
            call cleanup()
            return
        end if
        serial = serial + 1
        write(buf, '(I0,"-",I0)') GetCurrentProcessId(), serial
        pipe_name = wide('\\.\pipe\fterm-'//trim(buf))
        w%out_read = CreateNamedPipeW(pipe_name, ior(ior(PIPE_ACCESS_INBOUND, FILE_FLAG_OVERLAPPED), &
                                      FILE_FLAG_FIRST_PIPE_INSTANCE), ior(ior(PIPE_TYPE_BYTE, PIPE_WAIT), &
                                      PIPE_REJECT_REMOTE_CLIENTS), 1_c_int32_t, 0_c_int32_t, &
                                      int(READ_BUF, c_int32_t), 0_c_int32_t, c_null_ptr)
        if (w%out_read == INVALID_HANDLE_VALUE) then
            w%out_read = 0
            call cleanup()
            return
        end if
        out_write = CreateFileW(pipe_name, GENERIC_WRITE, 0_c_int32_t, c_null_ptr, OPEN_EXISTING, 0_c_int32_t, &
                                0_c_intptr_t)
        if (out_write == INVALID_HANDLE_VALUE) then
            out_write = 0
            call cleanup()
            return
        end if
        w%ov%event = CreateEventW(c_null_ptr, 1_c_int, 0_c_int, c_null_ptr)   ! manual reset
        if (w%ov%event == 0) then
            call cleanup()
            return
        end if

        hr = create_pc(coord(r, c), in_read, out_write, 0_c_int32_t, w%pc)
        if (hr < 0) then                               ! FAILED(hr)
            call cleanup(hr)
            return
        end if
        ok = CloseHandle(in_read)                      ! the console has its own handles now
        ok = CloseHandle(out_write)
        in_read = 0
        out_write = 0

        ! the process, with the pseudo console as an attribute
        attr_size = 0
        ok = InitializeProcThreadAttributeList(c_null_ptr, 1_c_int32_t, 0_c_int32_t, attr_size)
        allocate(attrs(max(1_c_size_t, attr_size)))
        si%cb = 112                                    ! sizeof(STARTUPINFOEXW)
        si%attribute_list = c_loc(attrs)
        if (InitializeProcThreadAttributeList(si%attribute_list, 1_c_int32_t, 0_c_int32_t, attr_size) == 0) then
            call cleanup()
            return
        end if
        if (UpdateProcThreadAttribute(si%attribute_list, 0_c_int32_t, PROC_THREAD_ATTRIBUTE_PSEUDOCONSOLE, w%pc, &
                                      c_sizeof(w%pc), c_null_ptr, c_null_ptr) == 0) then
            call DeleteProcThreadAttributeList(si%attribute_list)
            call cleanup()
            return
        end if

        cmd = ''
        call append_arg(cmd, program)
        if (present(args)) then
            do i = 1, size(args)
                call append_arg(cmd, trim(args(i)))
            end do
        end if
        cmdline = wide(cmd)
        cwd_ptr = c_null_ptr
        if (present(cwd)) then
            if (len_trim(cwd) > 0) then
                wcwd = wide(trim(cwd))
                cwd_ptr = c_loc(wcwd)
            end if
        end if

        ! the environment: set here, copied by CreateProcessW, then restored
        ! (32767 characters is the largest value Windows allows)
        call environment_list(env, names, values, unset)
        allocate(old_values(32768, size(names)), old_len(size(names)))
        do i = 1, size(names)
            old_len(i) = GetEnvironmentVariableW(wide(from_c(names(i))), old_values(:, i), 32768_c_int32_t)
            if (unset(i)) then
                ok = SetEnvironmentVariableW(wide(from_c(names(i))), c_null_ptr)
            else
                wvalue = wide(from_c(values(i)))
                ok = SetEnvironmentVariableW(wide(from_c(names(i))), c_loc(wvalue))
            end if
        end do
        ok = CreateProcessW(c_null_ptr, cmdline, c_null_ptr, c_null_ptr, 0_c_int, EXTENDED_STARTUPINFO_PRESENT, &
                            c_null_ptr, cwd_ptr, si, pi)
        err = GetLastError()
        do i = size(names), 1, -1
            if (old_len(i) > 0) then
                wvalue = [old_values(1:old_len(i), i), 0_c_int16_t]
                ok = SetEnvironmentVariableW(wide(from_c(names(i))), c_loc(wvalue))
            else
                ok = SetEnvironmentVariableW(wide(from_c(names(i))), c_null_ptr)
            end if
        end do
        call DeleteProcThreadAttributeList(si%attribute_list)
        if (pi%process == 0) then
            call cleanup(err)
            return
        end if
        ok = CloseHandle(pi%thread)
        w%process = pi%process
        self%win => w
        call start_read(w)
    contains
        !> Report a failed start through `stat` and `errmsg`.
        subroutine fail(code, msg)
            integer(c_int32_t), intent(in) :: code   !! the error number (for stat)
            character(len=*), intent(in) :: msg   !! what went wrong (for errmsg)
            if (present(stat)) stat = int(code)
            if (present(errmsg)) errmsg = 'could not start '//program//': '//msg
        end subroutine fail
        !> Undo a failed start.
        subroutine cleanup(code)
            integer(c_int32_t), intent(in), optional :: code   !! the error number (default: GetLastError())
            integer(c_int32_t) :: e
            procedure(close_pc_fn), pointer :: close_pc
            if (present(code)) then
                e = code
            else
                e = GetLastError()
            end if
            if (e == 0) e = ERROR_GEN_FAILURE
            if (in_read /= 0) ok = CloseHandle(in_read)
            if (out_write /= 0) ok = CloseHandle(out_write)
            if (c_associated(w%pc) .and. c_associated(w%close_pc)) then
                call c_f_procpointer(w%close_pc, close_pc)
                call close_pc(w%pc)
            end if
            if (w%in_write /= 0) ok = CloseHandle(w%in_write)
            if (w%out_read /= 0) ok = CloseHandle(w%out_read)
            if (w%ov%event /= 0) ok = CloseHandle(w%ov%event)
            deallocate(w)
            call fail(e, 'Windows error')
        end subroutine cleanup
    end subroutine pty_spawn

    !> Start the next overlapped read (unless one is in progress, or data is waiting).
    subroutine start_read(w)
        type(win_pty_t), target, intent(inout) :: w   !! the Windows side of the pty
        integer(c_int) :: ok
        if (w%pending .or. w%broken .or. w%have > w%pos) return
        w%have = 0
        w%pos = 0
        ok = ResetEvent(w%ov%event)
        if (ReadFile(w%out_read, c_loc(w%buf), int(READ_BUF, c_int32_t), c_null_ptr, c_loc(w%ov)) /= 0) then
            w%pending = .true.                        ! done at once: the event is set
        else if (GetLastError() == ERROR_IO_PENDING) then
            w%pending = .true.
        else
            w%broken = .true.
            ok = SetEvent(w%ov%event)                 ! wake the reader, which then sees the end
        end if
    end subroutine start_read

    !> Read what is available (without waiting): the bytes of the completed overlapped
    !> read, '' if it is still in progress. When the output has ended, `closed` becomes true.
    function pty_read(self, max_bytes) result(s)
        class(pty_t), intent(inout) :: self   !! the pseudo-terminal
        integer, intent(in), optional :: max_bytes   !! the most bytes to return (default PTY_READ_SIZE)
        character(len=:), allocatable :: s
        integer(c_int32_t) :: n, e
        integer :: m, k, i
        s = ''
        if (.not. self%is_open() .or. self%closed) return
        m = PTY_READ_SIZE
        if (present(max_bytes)) m = max(1, max_bytes)
        associate (w => self%win)
            if (w%pending) then
                if (GetOverlappedResult(w%out_read, c_loc(w%ov), n, 0_c_int) /= 0) then
                    w%pending = .false.
                    w%have = int(n)
                    w%pos = 0
                else
                    e = GetLastError()
                    if (e == ERROR_IO_INCOMPLETE .or. e == ERROR_IO_PENDING) return   ! nothing yet
                    w%pending = .false.
                    w%broken = .true.
                end if
            end if
            if (w%have > w%pos) then
                k = min(m, w%have - w%pos)
                s = repeat(' ', k)
                do i = 1, k
                    s(i:i) = w%buf(w%pos + i)
                end do
                w%pos = w%pos + k
                call start_read(w)                     ! (once the buffer is empty)
                return
            end if
            if (w%broken) then
                self%closed = .true.
                return
            end if
            call start_read(w)
        end associate
    end function pty_read

    !> Send bytes to the program (WriteFile to the console's input pipe); the number written, -1 on failure.
    integer function pty_write(self, bytes) result(done)
        class(pty_t), intent(inout) :: self   !! the pseudo-terminal
        character(len=*), intent(in) :: bytes   !! the bytes to send
        character(kind=c_char), allocatable :: buf(:)
        integer(c_int32_t) :: n
        integer :: i
        done = -1
        if (.not. self%is_open()) return
        done = 0
        if (len(bytes) == 0) return
        allocate(buf(len(bytes)))
        do i = 1, len(bytes)
            buf(i) = bytes(i:i)
        end do
        if (WriteFile(self%win%in_write, buf, int(len(bytes), c_int32_t), n, c_null_ptr) == 0) then
            done = -1
        else
            done = int(n)
        end if
    end function pty_write

    !> Tell the program the console's new size (ResizePseudoConsole).
    subroutine pty_resize(self, rows, cols)
        class(pty_t), intent(inout) :: self   !! the pseudo-terminal
        integer, intent(in) :: rows, cols   !! the new size
        procedure(resize_pc_fn), pointer :: resize_pc
        integer(c_int32_t) :: hr
        if (.not. self%is_open()) return
        if (.not. c_associated(self%win%resize_pc)) return
        call c_f_procpointer(self%win%resize_pc, resize_pc)
        hr = resize_pc(self%win%pc, coord(rows, cols))
    end subroutine pty_resize

    !> True once the program has exited; its exit code is then in `exit_status`.
    logical function pty_poll_exit(self)
        class(pty_t), intent(inout) :: self   !! the pseudo-terminal
        integer(c_int32_t) :: code
        if (.not. self%exited .and. self%is_open()) then
            if (WaitForSingleObject(self%win%process, 0_c_int32_t) == WAIT_OBJECT_0) then
                self%exited = .true.
                if (GetExitCodeProcess(self%win%process, code) /= 0) then
                    self%exit_status = int(code)
                else
                    self%exit_status = -1
                end if
            end if
        end if
        pty_poll_exit = self%exited
    end function pty_poll_exit

    !> End the program (TerminateProcess: Windows has no hang-up signal).
    subroutine pty_kill(self)
        class(pty_t), intent(inout) :: self   !! the pseudo-terminal
        integer(c_int) :: ok
        if (.not. self%is_open() .or. self%exited) return
        ok = TerminateProcess(self%win%process, 1_c_int32_t)
    end subroutine pty_kill

    !> End the program if it still runs, close the pseudo console (which
    !> ends its output: a program's exit alone does not), free everything.
    subroutine pty_close(self)
        class(pty_t), intent(inout) :: self   !! the pseudo-terminal
        procedure(close_pc_fn), pointer :: close_pc
        integer(c_int32_t) :: n
        integer(c_int) :: ok
        logical :: done
        if (.not. self%is_open()) return
        done = self%poll_exit()
        if (.not. done) call self%kill()
        associate (w => self%win)
            if (c_associated(w%pc) .and. c_associated(w%close_pc)) then
                call c_f_procpointer(w%close_pc, close_pc)
                call close_pc(w%pc)
            end if
            if (w%pending) then
                ok = CancelIoEx(w%out_read, c_loc(w%ov))
                ok = GetOverlappedResult(w%out_read, c_loc(w%ov), n, 1_c_int)
            end if
            if (w%in_write /= 0) ok = CloseHandle(w%in_write)
            if (w%out_read /= 0) ok = CloseHandle(w%out_read)
            if (w%ov%event /= 0) ok = CloseHandle(w%ov%event)
            if (w%process /= 0) ok = CloseHandle(w%process)
        end associate
        deallocate(self%win)
        self%closed = .true.
    end subroutine pty_close

    !> The overlapped read's event, to watch with QWinEventNotifier; -1 if not open.
    integer(c_intptr_t) function pty_notify_handle(self)
        class(pty_t), intent(in) :: self   !! the pseudo-terminal
        pty_notify_handle = -1
        if (self%is_open()) pty_notify_handle = self%win%ov%event
    end function pty_notify_handle
#endif

end module fterm_pty
