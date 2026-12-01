!> The pseudo-terminal: spawn short commands and read their output; the
!> child sees a terminal of the right size; exit status; kill; a session
!> answering the program's cursor-position query.
program test_pty

    use fterm_pty
    use fterm_session
    use fterm_testing
    implicit none

    type(pty_t) :: p
    type(session_t) :: ses
    character(len=:), allocatable :: out
    integer :: stat
    character(len=256) :: term_before = '', term_after = ''
    logical :: term_set
    real :: t0
    logical :: got
    logical :: done
    integer :: n

    if (platform() == PLATFORM_WINDOWS) then
        ! ---- Windows: cmd /c
        call p%spawn('cmd.exe', [character(len=24) :: '/c', 'echo fterm-hello'], rows=30, cols=100, stat=stat)
        call check(stat == 0, 'spawn cmd')
        out = read_all(p, 10.0)
        call check(index(out, 'fterm-hello') > 0, 'read the output of cmd /c echo')
        call check(p%exited .and. p%exit_status == 0, 'exit status 0')
        call p%close()
        call finish('test_pty')
        stop
    end if

    ! ---- output, a terminal, the size
    call p%spawn('sh', [character(len=80) :: '-c', &
                 'printf "hello\n"; test -t 0 && echo TTY; stty size; echo "TERM=$TERM"; exit 3'], &
                 rows=30, cols=100, stat=stat)
    call check(stat == 0 .and. p%is_open(), 'spawn sh')
    out = read_all(p, 10.0)
    call check(index(out, 'hello') > 0, 'read the output')
    call check(index(out, 'TTY') > 0, 'the child sees a terminal')
    call check(index(out, '30 100') > 0, 'the child sees the size (stty size)')
    call check(index(out, 'TERM=xterm-256color') > 0, 'TERM is set')
    call check(p%exited .and. p%exit_status == 3, 'exit status 3')
    call p%close()
    call check(.not. p%is_open(), 'closed')

    ! ---- resize, the working directory, the environment
    call p%spawn('sh', [character(len=80) :: '-c', 'sleep 0.3; stty size; pwd; echo "X=$FTERM_X"'], cwd='/', &
                 env=[character(len=16) :: 'FTERM_X=42'], rows=10, cols=20)
    call p%resize(40, 120)
    out = read_all(p, 10.0)
    call check(index(out, '40 120') > 0, 'resize')
    call check(index(out, achar(10)//'/'//achar(13)) > 0 .or. index(out, achar(10)//'/'//achar(10)) > 0, 'cwd')
    call check(index(out, 'X=42') > 0, 'environment')
    call p%close()

    ! ---- the parent's environment is restored after the child is started
    call get_environment_variable('TERM', term_before, status=stat)
    term_set = stat == 0
    call p%spawn('sh', [character(len=40) :: '-c', 'echo "T=$TERM U=${FTERM_GONE-unset}"'], &
                 env=[character(len=16) :: 'FTERM_GONE'])
    out = read_all(p, 10.0)
    call check(index(out, 'T=xterm-256color U=unset') > 0, 'the child: TERM set, a variable removed')
    call p%close()
    call get_environment_variable('TERM', term_after, status=stat)
    call check((stat == 0 .eqv. term_set) .and. term_after == term_before, 'the parent: TERM restored')

    ! ---- kill
    call p%spawn('sh', [character(len=16) :: '-c', 'sleep 30'])
    call p%kill()
    out = read_all(p, 5.0)
    call check(p%exited, 'kill ends the program')
    call p%close()

    ! ---- busy: a program other than the one started is in the foreground
    call p%spawn('cat')
    call nap()
    call check(.not. p%busy(), 'busy: not the program itself')
    call p%kill()
    out = read_all(p, 5.0)
    call p%close()
    ! an interactive shell gives the terminal to each command it runs
    call p%spawn('sh', [character(len=8) :: '-i'])
    t0 = wall()
    do while (wall() - t0 < 0.3)
        call nap()
    end do
    call check(.not. p%busy(), 'busy: not a shell at its prompt')
    n = p%write('sleep 1; exit'//achar(10))
    got = .false.
    t0 = wall()
    do while (.not. got .and. wall() - t0 < 2.0)
        got = p%busy()
        call nap()
    end do
    call check(got, 'busy: a shell running a command')
    out = read_all(p, 5.0)
    call check(.not. p%busy(), 'busy: not after the program exits')
    call p%close()

    ! ---- a program that does not exist
    call p%spawn('fterm-no-such-program', stat=stat)
    out = read_all(p, 5.0)
    call check(p%exited .and. p%exit_status == 127, 'exec failure: status 127')
    call p%close()

    ! ---- a session: output to the screen, replies to the program
    call ses%init(24, 80)
    call ses%start('sh', [character(len=120) :: '-c', &
                   'stty raw -echo; printf "\033[5;7H\033[6n"; dd bs=1 count=6 2>/dev/null | od -c | head -1'], &
                   stat=stat)
    call check(stat == 0, 'session started')
    done = .false.
    call wait_session(ses, 10.0)
    call check(index(ses%screen%text(), '[   5   ;   7   R') > 0, 'the session replied to DSR 6')
    if (index(ses%screen%text(), '[   5   ;   7   R') == 0) print '(A)', ses%screen%text()
    call check(.not. ses%is_running() .and. ses%exit_status == 0, 'session finished')
    call ses%close()

    ! ---- no deadlock: input sent while the program is busy writing (and
    ! not reading) is queued, not waited for, and arrives once it reads
    call ses%init(24, 80)
    call ses%start('sh', [character(len=120) :: '-c', &
                   'stty raw -echo; head -c 2000000 /dev/zero | tr "\0" x; head -c 100000 | wc -c'], stat=stat)
    t0 = wall()
    do while (index(ses%screen%text(), 'x') == 0 .and. wall() - t0 < 10.0)   ! (raw mode is on)
        got = ses%pump()
    end do
    t0 = wall()
    call ses%send(repeat('y', 100000))
    call check(wall() - t0 < 0.5, 'sending to a busy program does not wait')
    call check(ses%pending(), 'what it cannot take yet is queued')
    call wait_session(ses, 30.0)
    call check(index(ses%screen%text(), '100000') > 0 .and. ses%exit_status == 0, &
               'all the queued input arrived')
    call ses%close()

    call finish('test_pty')

contains

    real function wall()
        call cpu_or_wall(wall)
    end function wall

    !> Everything the program writes, until it exits (or `timeout` seconds).
    function read_all(p, timeout) result(s)
        type(pty_t), intent(inout) :: p
        real, intent(in) :: timeout
        character(len=:), allocatable :: s, chunk
        real :: t0, t
        s = ''
        call cpu_or_wall(t0)
        do
            chunk = p%read()
            s = s // chunk
            if (p%closed .and. p%poll_exit()) exit
            if (len(chunk) == 0) then
                if (p%poll_exit()) then
                    chunk = p%read()
                    s = s // chunk
                    exit
                end if
                call nap()
            end if
            call cpu_or_wall(t)
            if (t - t0 > timeout) exit
        end do
    end function read_all

    subroutine wait_session(ses, timeout)
        type(session_t), intent(inout) :: ses
        real, intent(in) :: timeout
        real :: t0, t
        logical :: got
        call cpu_or_wall(t0)
        do
            got = ses%pump()
            if (ses%check_exit()) exit
            if (.not. got) call nap()
            call cpu_or_wall(t)
            if (t - t0 > timeout) exit
        end do
    end subroutine wait_session

    subroutine cpu_or_wall(t)
        real, intent(out) :: t
        integer :: count, rate
        call system_clock(count, rate)
        t = real(count) / real(rate)
    end subroutine cpu_or_wall

    !> Wait about 10 ms (busy, but standard Fortran has no sleep).
    subroutine nap()
        real :: t0, t
        call cpu_or_wall(t0)
        do
            call cpu_or_wall(t)
            if (t - t0 > 0.01) exit
        end do
    end subroutine nap

end program test_pty
