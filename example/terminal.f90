!> A terminal window: a QtfTerminal running the user's shell ($SHELL, or
!> /bin/sh; cmd.exe on Windows), with Edit and View menus. The program's
!> title becomes the window title; the window closes when the shell exits.
!>
!>     pixi run example
!>     (or: python build/dependencies/qt-fortran/tools/fpm_qt.py run --profile release --example terminal)
!>
!> Arguments, if any, are the program to run and its arguments:
!>
!>     python build/dependencies/qt-fortran/tools/fpm_qt.py run --profile release --example terminal -- htop
!>
!> Shortcuts (Cmd on macOS, Ctrl+Shift elsewhere, so that Ctrl keys reach the
!> shell): copy C, paste V, select all A, clear K, bigger/smaller text = and -,
!> normal size 0. Shift+PgUp / Shift+PgDn and the wheel scroll back.
module terminal_slots

    use iso_c_binding, only: c_double
    use qt
    use fterm
    implicit none

    real(c_double), parameter :: DEFAULT_SIZE = 13.0_c_double

    type :: app_state
        type(QMainWindow) :: window
        type(QtfTerminal) :: term
        real(c_double) :: font_size = DEFAULT_SIZE
    end type app_state

contains

    subroutine on_title(title, data)
        character(len=*), intent(in) :: title
        class(*), intent(inout), optional :: data
        select type (data)
        type is (app_state)
            if (len(title) > 0) then
                call data%window%setWindowTitle(title)
            else
                call data%window%setWindowTitle('fterm')
            end if
        end select
    end subroutine on_title

    subroutine on_finished(code, data)
        integer, intent(in) :: code
        class(*), intent(inout), optional :: data
        write(*, '(A,I0)') 'fterm example: the program exited with status ', code
        call QApplication_quit()
    end subroutine on_finished

    subroutine on_copy(data)
        class(*), intent(inout), optional :: data
        select type (data)
        type is (app_state)
            call data%term%copy()
        end select
    end subroutine on_copy

    subroutine on_paste(data)
        class(*), intent(inout), optional :: data
        select type (data)
        type is (app_state)
            call data%term%paste()
        end select
    end subroutine on_paste

    subroutine on_select_all(data)
        class(*), intent(inout), optional :: data
        select type (data)
        type is (app_state)
            call data%term%selectAll()
        end select
    end subroutine on_select_all

    subroutine on_clear(data)
        class(*), intent(inout), optional :: data
        select type (data)
        type is (app_state)
            call data%term%clear()
        end select
    end subroutine on_clear

    subroutine on_bigger(data)
        class(*), intent(inout), optional :: data
        select type (data)
        type is (app_state)
            call zoom(data, data%font_size + 1)
        end select
    end subroutine on_bigger

    subroutine on_smaller(data)
        class(*), intent(inout), optional :: data
        select type (data)
        type is (app_state)
            call zoom(data, data%font_size - 1)
        end select
    end subroutine on_smaller

    subroutine on_normal(data)
        class(*), intent(inout), optional :: data
        select type (data)
        type is (app_state)
            call zoom(data, DEFAULT_SIZE)
        end select
    end subroutine on_normal

    subroutine zoom(s, size)
        type(app_state), intent(inout) :: s
        real(c_double), intent(in) :: size
        s%font_size = min(max(size, 6.0_c_double), 48.0_c_double)
        call s%term%setTerminalFont(pointSize=s%font_size)
    end subroutine zoom

    subroutine on_quit(data)
        class(*), intent(inout), optional :: data
        call QApplication_quit()
    end subroutine on_quit

    !> A menu item with a shortcut, connected to `slot`.
    subroutine add_item(menu, s, text, shortcut, slot)
        type(QMenu), intent(in) :: menu
        type(app_state), intent(inout), target :: s
        character(len=*), intent(in) :: text, shortcut
        procedure(qt_slot) :: slot
        type(QAction) :: a
        a = QAction(text, s%window)
        if (shortcut /= '') call a%setShortcut(shortcut)
        call a%triggered%connect(slot, s)
        call menu%addAction(a)
    end subroutine add_item

end module terminal_slots

program terminal

    use qt
    use fterm
    use terminal_slots
    implicit none

    type(QApplication) :: app
    type(app_state), target :: state
    type(QMenuBar) :: bar
    type(QMenu) :: file_menu, edit_menu, view_menu
    character(len=:), allocatable :: program_name, m
    character(len=1024) :: arg
    character(len=1024), allocatable :: args(:)
    integer :: n, i, stat, ierr

    app = QApplication()

    ! the program to run: the command line, or the user's shell
    n = command_argument_count()
    if (n > 0) then
        call get_command_argument(1, arg)
        program_name = trim(arg)
        allocate(args(n - 1))
        do i = 2, n
            call get_command_argument(i, args(i - 1))
        end do
    else if (platform() == PLATFORM_WINDOWS) then
        program_name = 'cmd.exe'
        allocate(args(0))
    else
        call get_environment_variable('SHELL', arg, status=stat)
        program_name = '/bin/sh'
        if (stat == 0 .and. len_trim(arg) > 0) program_name = trim(arg)
        allocate(args(1))
        args(1) = '-l'                    ! a login shell, like a terminal window
    end if

    state%window = QMainWindow()
    call state%window%setWindowTitle('fterm')
    state%term = QtfTerminal(state%window)
    call state%term%setTerminalFont(pointSize=state%font_size)
    call state%window%setCentralWidget(state%term)
    call state%term%titleChanged%connect(on_title, state)
    call state%term%finished%connect(on_finished, state)

    ! menus: "Ctrl" in a shortcut is Cmd on macOS; elsewhere use Ctrl+Shift
    ! so that Ctrl+C, Ctrl+V, ... still reach the shell
    if (platform() == PLATFORM_MACOS) then
        m = 'Ctrl+'
    else
        m = 'Ctrl+Shift+'
    end if
    bar = state%window%menuBar()
    file_menu = bar%addMenu('&File')
    call add_item(file_menu, state, '&Quit', m//'Q', on_quit)
    edit_menu = bar%addMenu('&Edit')
    call add_item(edit_menu, state, '&Copy', m//'C', on_copy)
    call add_item(edit_menu, state, '&Paste', m//'V', on_paste)
    call add_item(edit_menu, state, 'Select &All', m//'A', on_select_all)
    call add_item(edit_menu, state, 'C&lear', m//'K', on_clear)
    view_menu = bar%addMenu('&View')
    call add_item(view_menu, state, '&Bigger Text', m//'=', on_bigger)
    call add_item(view_menu, state, '&Smaller Text', m//'-', on_smaller)
    call add_item(view_menu, state, '&Normal Size', m//'0', on_normal)

    call state%term%start(program_name, args, stat=stat)
    if (stat /= 0) then
        write(*, '(A,I0,A)') 'fterm example: could not start '//program_name//' (error ', stat, ')'
        stop 1
    end if

    call state%window%show()
    call state%term%setFocus()
    ierr = app%exec()

end program terminal
