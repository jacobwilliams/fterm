!> A terminal session: a program on a pseudo-terminal, and the screen its
!> output is drawn on. Output goes pty -> parser -> screen; keys and the
!> screen's replies go back to the pty; a resize changes both.
!>
!> No Qt here: the widget calls `pump` when the pty's notify handle fires.
!> Without `start`, a session is just a screen: `feed` it output directly.
module fterm_session

    use fterm_screen, only: screen_t, mark_t
    use fterm_pty, only: pty_t
    implicit none
    private

    integer, parameter, public :: SESSION_PUMP_LIMIT = 1048576   !! bytes per `pump`, so the GUI stays responsive
    integer, parameter, public :: SESSION_QUEUE_LIMIT = 4194304  !! unsent input kept at most (more is dropped)

    !> A program and its screen.
    type, public :: session_t
        type(screen_t) :: screen
        type(pty_t) :: pty
        logical :: started = .false.
        logical :: finished = .false.     !! the program exited (and its output was read)
        integer :: exit_status = 0
        integer :: told_rows = -1, told_cols = -1   !! the size the program was last given
        !> Input not yet taken by the program. Writing never waits (a program
        !> blocked on its output does not read its input: waiting would
        !> deadlock), so what does not fit waits here, and goes out after
        !> each read of the program's output, or when the terminal is
        !> writable again (the widget watches for that while `pending()`).
        character(len=:), allocatable :: queue
    contains
        procedure :: init => session_init
        procedure :: start => session_start
        procedure :: feed => session_feed
        procedure :: pump => session_pump
        procedure :: send => session_send
        procedure :: resize => session_resize
        procedure :: notify_size => session_notify_size
        procedure :: flush => session_flush
        procedure :: pending => session_pending
        procedure :: check_exit => session_check_exit
        procedure :: is_running => session_is_running
        procedure :: busy => session_busy
        procedure :: close => session_close
    end type session_t

contains

    !> A session with a screen of `rows` x `cols` and `scrollback` lines of history.
    subroutine session_init(self, rows, cols, scrollback)
        class(session_t), intent(inout) :: self   !! the session
        integer, intent(in) :: rows, cols   !! the screen size
        integer, intent(in), optional :: scrollback   !! lines of scrollback kept
        call self%screen%init(rows, cols, scrollback)
    end subroutine session_init

    !> Start `program` with `args` in `cwd` on a terminal of the screen's size
    !> (see pty_t%spawn). `stat` is 0 on success.
    subroutine session_start(self, program, args, cwd, env, stat, errmsg)
        class(session_t), intent(inout) :: self   !! the session
        character(len=*), intent(in) :: program   !! the program to run
        character(len=*), intent(in), optional :: args(:)   !! its arguments (each trimmed)
        character(len=*), intent(in), optional :: cwd   !! its working directory
        character(len=*), intent(in), optional :: env(:)   !! "NAME=VALUE" items for its environment
        integer, intent(out), optional :: stat   !! 0 on success, else the system's error number
        character(len=:), allocatable, intent(out), optional :: errmsg   !! what went wrong, on failure
        integer :: st
        if (.not. allocated(self%screen%lines)) call self%screen%init(24, 80)
        call self%close()
        call self%pty%spawn(program, args, cwd, env, self%screen%rows, self%screen%cols, st, errmsg)
        if (present(stat)) stat = st
        self%started = st == 0
        self%told_rows = self%screen%rows
        self%told_cols = self%screen%cols
        self%queue = ''
        self%finished = .false.
        self%exit_status = 0
    end subroutine session_start

    !> Output for the screen (from the program, or from a test). Replies the
    !> screen produces are sent to the program.
    subroutine session_feed(self, bytes)
        class(session_t), intent(inout) :: self   !! the session
        character(len=*), intent(in) :: bytes   !! output for the screen
        call self%screen%feed(bytes)
        if (len(self%screen%response) > 0) call self%send(self%screen%take_response())
    end subroutine session_feed

    !> Read and process the program's output that is available now (up to
    !> SESSION_PUMP_LIMIT bytes). True if there was any.
    logical function session_pump(self) result(got)
        class(session_t), intent(inout) :: self   !! the session
        character(len=:), allocatable :: s
        integer :: total
        got = .false.
        total = 0
        call self%flush()
        do while (self%pty%is_open() .and. .not. self%pty%closed)
            s = self%pty%read()
            if (len(s) == 0) exit
            got = .true.
            call self%feed(s)
            call self%flush()                 ! reading may have let the program read again
            total = total + len(s)
            if (total >= SESSION_PUMP_LIMIT) exit
        end do
    end function session_pump

    !> Send bytes to the program (keys, paste, replies). Never waits: what
    !> the program does not take now is queued (see `queue`).
    subroutine session_send(self, bytes)
        class(session_t), intent(inout) :: self   !! the session
        character(len=*), intent(in) :: bytes   !! the bytes to send
        if (.not. self%pty%is_open() .or. self%finished) return
        if (.not. allocated(self%queue)) self%queue = ''
        if (len(self%queue) + len(bytes) > SESSION_QUEUE_LIMIT) return   ! the program is not reading
        self%queue = self%queue // bytes
        call self%flush()
    end subroutine session_send

    !> Write as much of the queued input as the program takes now.
    subroutine session_flush(self)
        class(session_t), intent(inout) :: self   !! the session
        integer :: n
        if (.not. allocated(self%queue)) return
        if (len(self%queue) == 0) return
        if (.not. self%pty%is_open()) then
            self%queue = ''
            return
        end if
        n = self%pty%write(self%queue)
        if (n < 0) then
            self%queue = ''                   ! the terminal is gone
        else if (n > 0) then
            self%queue = self%queue(n + 1:)
        end if
    end subroutine session_flush

    !> True while queued input waits for the program.
    logical function session_pending(self)
        class(session_t), intent(in) :: self   !! the session
        session_pending = .false.
        if (allocated(self%queue)) session_pending = len(self%queue) > 0
    end function session_pending

    !> Resize the screen and (unless `notify` is false) tell the program.
    !> While a window is being dragged, resize with notify=.false. and call
    !> `notify_size` once it settles: the program (a shell redrawing its
    !> prompt) then redraws once, for the size the screen really has.
    subroutine session_resize(self, rows, cols, notify, marks)
        class(session_t), intent(inout) :: self   !! the session
        integer, intent(in) :: rows, cols   !! the new size
        logical, intent(in), optional :: notify   !! tell the program now (default: true)
        type(mark_t), intent(inout), optional :: marks(:)
            !! positions moved with their characters (see screen_resize)
        logical :: tell
        tell = .true.
        if (present(notify)) tell = notify
        if (rows /= self%screen%rows .or. cols /= self%screen%cols) call self%screen%resize(rows, cols, marks)
        if (tell) call self%notify_size()
    end subroutine session_resize

    !> Tell the program the screen's size (if it has changed since it was last told).
    subroutine session_notify_size(self)
        class(session_t), intent(inout) :: self   !! the session
        if (.not. self%pty%is_open()) return
        if (self%told_rows == self%screen%rows .and. self%told_cols == self%screen%cols) return
        call self%pty%resize(self%screen%rows, self%screen%cols)
        self%told_rows = self%screen%rows
        self%told_cols = self%screen%cols
    end subroutine session_notify_size

    !> True when the program has just been found to have exited (once): its
    !> remaining output has been read, and `exit_status` is set.
    logical function session_check_exit(self) result(now)
        class(session_t), intent(inout) :: self   !! the session
        logical :: got
        now = .false.
        if (.not. self%started .or. self%finished) return
        if (.not. self%pty%poll_exit()) return
        got = self%pump()                 ! what it wrote last
        self%finished = .true.
        self%exit_status = self%pty%exit_status
        now = .true.
    end function session_check_exit

    !> True while a started program has not exited.
    logical function session_is_running(self)
        class(session_t), intent(in) :: self   !! the session
        session_is_running = self%started .and. .not. self%finished
    end function session_is_running

    !> True while the program runs another in the foreground (a shell
    !> running a command; see pty_t%busy). Always false on Windows.
    logical function session_busy(self)
        class(session_t), intent(in) :: self   !! the session
        session_busy = self%is_running()
        if (session_busy) session_busy = self%pty%busy()
    end function session_busy

    !> End the program (if running) and close the terminal. The screen stays.
    subroutine session_close(self)
        class(session_t), intent(inout) :: self   !! the session
        if (self%pty%is_open()) then
            call self%pty%close()
            if (self%started .and. .not. self%finished) then
                self%finished = .true.
                self%exit_status = self%pty%exit_status
            end if
        end if
    end subroutine session_close

end module fterm_session
