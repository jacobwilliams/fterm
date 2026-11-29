!> A pseudo-terminal running a program: spawn, read, write, resize, kill, wait.
!>
!> The platform calls are in fterm_pty_c.c (forkpty on Unix, ConPTY on
!> Windows); this module is the Fortran interface to them. Reading never
!> blocks: watch `notify_handle()` (a descriptor for QSocketNotifier on Unix,
!> an event HANDLE for QWinEventNotifier on Windows) and read when it fires.
module fterm_pty

    use iso_c_binding, only: c_ptr, c_null_ptr, c_associated, c_int, c_long, c_char, c_intptr_t, &
                             c_null_char, c_loc
    implicit none
    private

    integer, parameter, public :: PTY_READ_SIZE = 65536    !! bytes read at a time

    !> What `platform()` returns.
    integer, parameter, public :: PLATFORM_UNIX = 1, PLATFORM_MACOS = 2, PLATFORM_WINDOWS = 3

    public :: platform

    !> A program on a pseudo-terminal.
    type, public :: pty_t
        type(c_ptr) :: handle = c_null_ptr
        logical :: closed = .false.      !! the output has ended
        logical :: exited = .false.      !! the program has exited (see `exit_status`)
        integer :: exit_status = 0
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
    end type pty_t

    interface
        function fterm_pty_spawn(program, argv, envp, cwd, rows, cols, pty) result(r) bind(C)
            import :: c_char, c_ptr, c_int
            character(kind=c_char), intent(in) :: program(*)
            type(c_ptr), intent(in) :: argv(*)
            type(c_ptr), value :: envp
            type(c_ptr), value :: cwd
            integer(c_int), value :: rows, cols
            type(c_ptr), intent(out) :: pty
            integer(c_int) :: r
        end function fterm_pty_spawn
        function fterm_pty_read(pty, buf, size) result(n) bind(C)
            import :: c_ptr, c_char, c_long
            type(c_ptr), value :: pty
            character(kind=c_char), intent(out) :: buf(*)
            integer(c_long), value :: size
            integer(c_long) :: n
        end function fterm_pty_read
        function fterm_pty_write(pty, buf, size) result(n) bind(C)
            import :: c_ptr, c_char, c_long
            type(c_ptr), value :: pty
            character(kind=c_char), intent(in) :: buf(*)
            integer(c_long), value :: size
            integer(c_long) :: n
        end function fterm_pty_write
        function fterm_pty_resize(pty, rows, cols) result(r) bind(C)
            import :: c_ptr, c_int
            type(c_ptr), value :: pty
            integer(c_int), value :: rows, cols
            integer(c_int) :: r
        end function fterm_pty_resize
        function fterm_pty_poll_exit(pty, status) result(r) bind(C)
            import :: c_ptr, c_int
            type(c_ptr), value :: pty
            integer(c_int), intent(out) :: status
            integer(c_int) :: r
        end function fterm_pty_poll_exit
        subroutine fterm_pty_kill(pty) bind(C)
            import :: c_ptr
            type(c_ptr), value :: pty
        end subroutine fterm_pty_kill
        subroutine fterm_pty_close(pty) bind(C)
            import :: c_ptr
            type(c_ptr), value :: pty
        end subroutine fterm_pty_close
        function fterm_platform() result(p) bind(C)
            import :: c_int
            integer(c_int) :: p
        end function fterm_platform
        function fterm_pty_notify_handle(pty) result(h) bind(C)
            import :: c_ptr, c_intptr_t
            type(c_ptr), value :: pty
            integer(c_intptr_t) :: h
        end function fterm_pty_notify_handle
    end interface

    !> A NUL-terminated copy of a string (a target for a C pointer).
    type :: cstring
        character(kind=c_char), allocatable :: s(:)
    end type cstring

contains

    !> The platform: PLATFORM_UNIX (Linux and others), PLATFORM_MACOS or PLATFORM_WINDOWS.
    integer function platform()
        platform = int(fterm_platform())
    end function platform

    subroutine to_c(str, cs)
        character(len=*), intent(in) :: str
        type(cstring), intent(out) :: cs
        integer :: i
        allocate(cs%s(len(str) + 1))
        do i = 1, len(str)
            cs%s(i) = str(i:i)
        end do
        cs%s(len(str) + 1) = c_null_char
    end subroutine to_c

    !> Start `program` (searched in PATH) with arguments `args` on a new
    !> pseudo-terminal of `rows` x `cols`. `cwd` is the working directory;
    !> `env` holds "NAME=VALUE" items added to the environment (after
    !> TERM=xterm-256color and COLORTERM=truecolor; a "NAME" alone removes
    !> NAME). Items of `args` and `env` are trimmed. `stat` is 0 on success
    !> (otherwise the system's error number) and `errmsg` describes a failure.
    subroutine pty_spawn(self, program, args, cwd, env, rows, cols, stat, errmsg)
        class(pty_t), intent(inout) :: self
        character(len=*), intent(in) :: program
        character(len=*), intent(in), optional :: args(:)
        character(len=*), intent(in), optional :: cwd
        character(len=*), intent(in), optional :: env(:)
        integer, intent(in), optional :: rows, cols
        integer, intent(out), optional :: stat
        character(len=:), allocatable, intent(out), optional :: errmsg
        type(cstring), allocatable, target :: cargs(:), cenv(:)
        type(cstring), target :: cprog, ccwd
        type(c_ptr), allocatable :: argv(:)
        type(c_ptr), allocatable, target :: envp(:)
        type(c_ptr) :: envp_ptr, cwd_ptr, h
        integer :: i, nargs, nenv, r, c
        integer(c_int) :: rc

        if (self%is_open()) call self%close()
        self%handle = c_null_ptr
        self%closed = .false.
        self%exited = .false.
        self%exit_status = 0
        nargs = 0
        if (present(args)) nargs = size(args)
        call to_c(program, cprog)
        allocate(cargs(nargs + 1), argv(nargs + 2))
        call to_c(program, cargs(1))                 ! argv[0]
        argv(1) = c_loc(cargs(1)%s)
        do i = 1, nargs
            call to_c(trim(args(i)), cargs(i + 1))
            argv(i + 1) = c_loc(cargs(i + 1)%s)
        end do
        argv(nargs + 2) = c_null_ptr

        envp_ptr = c_null_ptr
        if (present(env)) then
            nenv = size(env)
            allocate(cenv(nenv), envp(nenv + 1))
            do i = 1, nenv
                call to_c(trim(env(i)), cenv(i))
                envp(i) = c_loc(cenv(i)%s)
            end do
            envp(nenv + 1) = c_null_ptr
            envp_ptr = c_loc(envp)
        end if

        cwd_ptr = c_null_ptr
        if (present(cwd)) then
            if (len_trim(cwd) > 0) then
                call to_c(trim(cwd), ccwd)
                cwd_ptr = c_loc(ccwd%s)
            end if
        end if

        r = 24
        c = 80
        if (present(rows)) r = rows
        if (present(cols)) c = cols
        rc = fterm_pty_spawn(cprog%s, argv, envp_ptr, cwd_ptr, int(r, c_int), int(c, c_int), h)
        if (present(stat)) stat = int(rc)
        if (rc == 0) then
            self%handle = h
        else if (present(errmsg)) then
            errmsg = 'could not start '//program
        end if
    end subroutine pty_spawn

    !> True while the program's terminal is open (between spawn and close).
    logical function pty_is_open(self)
        class(pty_t), intent(in) :: self
        pty_is_open = c_associated(self%handle)
    end function pty_is_open

    !> Read what is available (without waiting): the bytes read, '' if there
    !> are none now. When the output has ended, `closed` becomes true.
    function pty_read(self, max_bytes) result(s)
        class(pty_t), intent(inout) :: self
        integer, intent(in), optional :: max_bytes
        character(len=:), allocatable :: s
        character(kind=c_char), allocatable :: buf(:)
        integer(c_long) :: n
        integer :: m, i
        s = ''
        if (.not. self%is_open() .or. self%closed) return
        m = PTY_READ_SIZE
        if (present(max_bytes)) m = max(1, max_bytes)
        allocate(buf(m))
        n = fterm_pty_read(self%handle, buf, int(m, c_long))
        if (n < 0) then
            self%closed = .true.
            return
        end if
        s = repeat(' ', int(n))
        do i = 1, int(n)
            s(i:i) = buf(i)
        end do
    end function pty_read

    !> Send bytes to the program (keys, pasted text, replies to queries).
    !> Returns the number written (-1 on failure).
    integer function pty_write(self, bytes) result(n)
        class(pty_t), intent(inout) :: self
        character(len=*), intent(in) :: bytes
        character(kind=c_char), allocatable :: buf(:)
        integer :: i
        n = -1
        if (.not. self%is_open()) return
        if (len(bytes) == 0) then
            n = 0
            return
        end if
        allocate(buf(len(bytes)))
        do i = 1, len(bytes)
            buf(i) = bytes(i:i)
        end do
        n = int(fterm_pty_write(self%handle, buf, int(len(bytes), c_long)))
    end function pty_write

    !> Tell the program the terminal's new size.
    subroutine pty_resize(self, rows, cols)
        class(pty_t), intent(inout) :: self
        integer, intent(in) :: rows, cols
        integer(c_int) :: r
        if (.not. self%is_open()) return
        r = fterm_pty_resize(self%handle, int(max(1, rows), c_int), int(max(1, cols), c_int))
    end subroutine pty_resize

    !> True once the program has exited; its exit code is then in `exit_status`
    !> (128 + the signal number if a signal ended it).
    logical function pty_poll_exit(self)
        class(pty_t), intent(inout) :: self
        integer(c_int) :: st
        if (.not. self%exited .and. self%is_open()) then
            if (fterm_pty_poll_exit(self%handle, st) /= 0) then
                self%exited = .true.
                self%exit_status = int(st)
            end if
        end if
        pty_poll_exit = self%exited
    end function pty_poll_exit

    !> Hang up the program (SIGHUP on Unix; TerminateProcess on Windows).
    subroutine pty_kill(self)
        class(pty_t), intent(inout) :: self
        if (self%is_open()) call fterm_pty_kill(self%handle)
    end subroutine pty_kill

    !> End the program if it still runs, and release the terminal.
    subroutine pty_close(self)
        class(pty_t), intent(inout) :: self
        logical :: done
        if (.not. self%is_open()) return
        done = self%poll_exit()
        call fterm_pty_close(self%handle)
        self%handle = c_null_ptr
        self%closed = .true.
    end subroutine pty_close

    !> What to watch for output: the master descriptor (Unix) or the read
    !> event's HANDLE (Windows); -1 if not open.
    integer(c_intptr_t) function pty_notify_handle(self)
        class(pty_t), intent(in) :: self
        pty_notify_handle = -1
        if (self%is_open()) pty_notify_handle = fterm_pty_notify_handle(self%handle)
    end function pty_notify_handle

end module fterm_pty
