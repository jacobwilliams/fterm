!> A terminal window with tabs: each tab is a QtfTerminal running a program.
!> The first tab runs the command line's program, or the user's shell
!> ($SHELL, or /bin/sh; cmd.exe on Windows); new tabs run the shell. A tab
!> is labeled with its program's title, and closes when its program exits;
!> the window closes with the last tab. A spinner before a tab's label
!> shows that its shell is running a command (QtfTerminal%isBusy), rather
!> than waiting at its prompt.
!>
!>     pixi run example
!>     (or: python build/dependencies/qt-fortran/tools/fpm_qt.py run --profile release --example terminal)
!>
!> Arguments, if any, are the program to run in the first tab and its arguments:
!>
!>     pixi run example htop
!>
!> Shortcuts (Cmd on macOS, Ctrl+Shift elsewhere, so that Ctrl keys reach the
!> shell): new tab T, close tab W, copy C, paste V, select all A, clear K,
!> bigger/smaller text = and -, normal size 0. Next/previous tab: Cmd+} and
!> Cmd+{ on macOS, Ctrl+PgDown and Ctrl+PgUp elsewhere. Shift+PgUp /
!> Shift+PgDn and the wheel scroll back.
module terminal_slots

    use iso_c_binding, only: c_double, c_associated
    use qt
    use fterm
    implicit none

    real(c_double), parameter :: DEFAULT_SIZE = 13.0_c_double
    integer, parameter :: LABEL_MAX = 24        !! longer titles are cut in the tab (bytes)

    ! the busy spinner: a character before the tab's label. (Not a tab icon:
    ! the macOS style lays out tabs with icons badly, cutting the labels.)
    integer, parameter :: SPIN_FRAMES = 10
    character(len=3), parameter :: SPIN(0:SPIN_FRAMES - 1) = &   ! Braille dots (UTF-8, 3 bytes each)
        ['⠋', '⠙', '⠹', '⠸', '⠼', '⠴', '⠦', '⠧', '⠇', '⠏']
    integer, parameter :: SPIN_MS = 80          !! a frame's time; tabs are checked as often
    integer, parameter :: SPIN_DELAY = 4        !! frames busy before it shows (no flash for quick commands)

    type :: tab_t
        type(QtfTerminal) :: term
        type(app_state), pointer :: app => null()
        character(len=:), allocatable :: title
        logical :: open = .true.
        integer :: busy_frames = 0              !! checks it has been busy for, in a row
        logical :: spinning = .false.           !! the label has the spinner
    end type tab_t

    !> A tab_t, allocated on its own so that it stays put: its signals point at it.
    type :: tab_ref
        type(tab_t), pointer :: p => null()
    end type tab_ref

    type :: app_state
        type(QMainWindow) :: window
        type(QTabWidget) :: tabs
        type(tab_ref), allocatable :: list(:)   !! every tab opened (closed ones too: see close_tab)
        real(c_double) :: font_size = DEFAULT_SIZE
        character(len=:), allocatable :: shell
        character(len=1024), allocatable :: shell_args(:)
        type(QTimer) :: timer
        integer :: frame = 0
    end type app_state

contains

    ! ---- tabs

    !> Open a tab running `program` and make it the current one.
    subroutine new_tab(app, program, args)
        type(app_state), intent(inout), target :: app
        character(len=*), intent(in) :: program
        character(len=*), intent(in) :: args(:)
        type(tab_t), pointer :: t
        integer :: stat, i
        allocate(t)
        t%app => app
        t%title = program_label(program)
        t%term = QtfTerminal(app%tabs)
        call t%term%setTerminalFont(pointSize=app%font_size)
        call t%term%titleChanged%connect(on_title, t)
        call t%term%finished%connect(on_finished, t)
        app%list = [app%list, tab_ref(t)]
        call app%tabs%addTab(t%term, t%title)
        i = app%tabs%count() - 1
        call app%tabs%setTabToolTip(i, t%title)
        call app%tabs%setCurrentIndex(i)
        call t%term%start(program, args, stat=stat)
        if (stat /= 0) then
            call t%term%feed('fterm example: could not start '//program//' (error '//itoa(stat)//')'//achar(13)//achar(10))
        end if
        call t%term%setFocus()
    end subroutine new_tab

    !> Close tab `t`: remove it and delete its terminal (which ends its program).
    !> Quit with the last tab.
    !>
    !> The tab_t is not deallocated: Qt may still be calling a slot with it
    !> (this may run from its own `finished` signal). It is a few bytes.
    subroutine close_tab(t)
        type(tab_t), intent(inout) :: t
        integer :: i
        if (.not. t%open) return
        t%open = .false.
        i = tab_index(t)
        if (i >= 0) call t%app%tabs%removeTab(i)
        call t%term%deleteLater()
        if (t%app%tabs%count() == 0) call QApplication_quit()
    end subroutine close_tab

    ! ---- the busy spinner

    !> Timer slot: turn the spinner in the tabs whose shell runs a command.
    !> (Busy is polled: the system does not say when the foreground changes.)
    subroutine on_tick(data)
        class(*), intent(inout), optional :: data
        type(tab_t), pointer :: t
        integer :: k
        logical :: was
        select type (data)
        type is (app_state)
            data%frame = modulo(data%frame + 1, SPIN_FRAMES)
            do k = 1, size(data%list)
                t => data%list(k)%p
                if (.not. t%open) cycle
                was = t%spinning
                if (t%term%isBusy()) then
                    t%busy_frames = t%busy_frames + 1
                else
                    t%busy_frames = 0
                end if
                t%spinning = t%busy_frames >= SPIN_DELAY
                if (t%spinning .or. was) call show_label(t)
            end do
        end select
    end subroutine on_tick

    !> Label tab `t` with its title, after the spinner's current frame if it is busy.
    subroutine show_label(t)
        type(tab_t), intent(in) :: t
        integer :: i
        i = tab_index(t)
        if (i < 0) return
        if (t%spinning) then
            call t%app%tabs%setTabText(i, trim(SPIN(t%app%frame))//' '//tab_label(t%title))
        else
            call t%app%tabs%setTabText(i, tab_label(t%title))
        end if
    end subroutine show_label

    !> The index of tab `t` in the tab widget (-1: not there). Tabs can be
    !> dragged to another place, so it is looked up each time.
    integer function tab_index(t)
        type(tab_t), intent(in) :: t
        type(QWidget) :: w
        integer :: i
        tab_index = -1
        do i = 0, t%app%tabs%count() - 1
            w = t%app%tabs%widget(i)
            if (c_associated(w%ptr, t%term%ptr)) then
                tab_index = i
                return
            end if
        end do
    end function tab_index

    !> The current tab (null if none).
    function current(app) result(t)
        type(app_state), intent(in) :: app
        type(tab_t), pointer :: t
        type(QWidget) :: w
        integer :: k, i
        t => null()
        i = app%tabs%currentIndex()
        if (i < 0) return
        w = app%tabs%widget(i)
        do k = 1, size(app%list)
            if (.not. app%list(k)%p%open) cycle
            if (c_associated(w%ptr, app%list(k)%p%term%ptr)) then
                t => app%list(k)%p
                return
            end if
        end do
    end function current

    !> The window title follows the current tab.
    subroutine show_title(app)
        type(app_state), intent(inout) :: app
        type(tab_t), pointer :: t
        t => current(app)
        if (.not. associated(t)) return
        call app%window%setWindowTitle(t%title)
    end subroutine show_title

    !> A tab's label: the title, cut to LABEL_MAX bytes (not in a UTF-8 character).
    function tab_label(title) result(s)
        character(len=*), intent(in) :: title
        character(len=:), allocatable :: s
        integer :: n
        if (len(title) <= LABEL_MAX) then
            s = title
            return
        end if
        n = LABEL_MAX
        do while (n > 1 .and. iand(iachar(title(n + 1:n + 1)), 192) == 128)   ! a continuation byte
            n = n - 1
        end do
        s = title(1:n)//'…'
    end function tab_label

    !> The label of a tab whose program has not set a title: the program's name.
    function program_label(program) result(s)
        character(len=*), intent(in) :: program
        character(len=:), allocatable :: s
        s = program(scan(program, '/\', back=.true.) + 1:)
        if (len(s) == 0) s = 'fterm'
    end function program_label

    pure function itoa(i) result(s)
        integer, intent(in) :: i
        character(len=:), allocatable :: s
        character(len=16) :: b
        write(b, '(I0)') i
        s = trim(b)
    end function itoa

    ! ---- terminal signals (data: the tab)

    subroutine on_title(title, data)
        character(len=*), intent(in) :: title
        class(*), intent(inout), optional :: data
        integer :: i
        select type (data)
        type is (tab_t)
            if (len(title) > 0) then
                data%title = title
            else
                data%title = 'fterm'
            end if
            call show_label(data)
            i = tab_index(data)
            if (i < 0) return
            call data%app%tabs%setTabToolTip(i, data%title)
            if (i == data%app%tabs%currentIndex()) call data%app%window%setWindowTitle(data%title)
        end select
    end subroutine on_title

    subroutine on_finished(code, data)
        integer, intent(in) :: code
        class(*), intent(inout), optional :: data
        select type (data)
        type is (tab_t)
            if (code /= 0) write(*, '(A,I0)') 'fterm example: '//data%title//' exited with status ', code
            call close_tab(data)
        end select
    end subroutine on_finished

    ! ---- tab widget signals (data: the app)

    subroutine on_current_changed(index, data)
        integer, intent(in) :: index
        class(*), intent(inout), optional :: data
        type(tab_t), pointer :: t
        select type (data)
        type is (app_state)
            if (index < 0) return
            call show_title(data)
            t => current(data)
            if (associated(t)) call t%term%setFocus()
        end select
    end subroutine on_current_changed

    subroutine on_close_requested(index, data)
        integer, intent(in) :: index
        class(*), intent(inout), optional :: data
        integer :: k
        type(QWidget) :: w
        select type (data)
        type is (app_state)
            w = data%tabs%widget(index)
            do k = 1, size(data%list)
                if (.not. data%list(k)%p%open) cycle
                if (c_associated(w%ptr, data%list(k)%p%term%ptr)) then
                    call close_tab(data%list(k)%p)
                    return
                end if
            end do
        end select
    end subroutine on_close_requested

    ! ---- menu actions (data: the app)

    subroutine on_new_tab(data)
        class(*), intent(inout), optional :: data
        select type (data)
        type is (app_state)
            call new_tab(data, data%shell, data%shell_args)
        end select
    end subroutine on_new_tab

    subroutine on_close_tab(data)
        class(*), intent(inout), optional :: data
        type(tab_t), pointer :: t
        select type (data)
        type is (app_state)
            t => current(data)
            if (associated(t)) call close_tab(t)
        end select
    end subroutine on_close_tab

    subroutine on_next_tab(data)
        class(*), intent(inout), optional :: data
        select type (data)
        type is (app_state)
            call step_tab(data, 1)
        end select
    end subroutine on_next_tab

    subroutine on_previous_tab(data)
        class(*), intent(inout), optional :: data
        select type (data)
        type is (app_state)
            call step_tab(data, -1)
        end select
    end subroutine on_previous_tab

    !> Go `by` tabs right (left if negative), round the ends.
    subroutine step_tab(app, by)
        type(app_state), intent(inout) :: app
        integer, intent(in) :: by
        integer :: n
        n = app%tabs%count()
        if (n > 1) call app%tabs%setCurrentIndex(modulo(app%tabs%currentIndex() + by, n))
    end subroutine step_tab

    subroutine on_copy(data)
        class(*), intent(inout), optional :: data
        type(tab_t), pointer :: t
        select type (data)
        type is (app_state)
            t => current(data)
            if (associated(t)) call t%term%copy()
        end select
    end subroutine on_copy

    subroutine on_paste(data)
        class(*), intent(inout), optional :: data
        type(tab_t), pointer :: t
        select type (data)
        type is (app_state)
            t => current(data)
            if (associated(t)) call t%term%paste()
        end select
    end subroutine on_paste

    subroutine on_select_all(data)
        class(*), intent(inout), optional :: data
        type(tab_t), pointer :: t
        select type (data)
        type is (app_state)
            t => current(data)
            if (associated(t)) call t%term%selectAll()
        end select
    end subroutine on_select_all

    subroutine on_clear(data)
        class(*), intent(inout), optional :: data
        type(tab_t), pointer :: t
        select type (data)
        type is (app_state)
            t => current(data)
            if (associated(t)) call t%term%clear()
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

    !> Set the text size of every tab (and of new ones).
    subroutine zoom(app, points)
        type(app_state), intent(inout) :: app
        real(c_double), intent(in) :: points
        integer :: k
        app%font_size = min(max(points, 6.0_c_double), 48.0_c_double)
        do k = 1, size(app%list)
            if (app%list(k)%p%open) call app%list(k)%p%term%setTerminalFont(pointSize=app%font_size)
        end do
    end subroutine zoom

    subroutine on_quit(data)
        class(*), intent(inout), optional :: data
        call QApplication_quit()
    end subroutine on_quit

    !> A menu item with a shortcut, connected to `slot`.
    subroutine add_item(menu, app, text, shortcut, slot)
        type(QMenu), intent(in) :: menu
        type(app_state), intent(inout), target :: app
        character(len=*), intent(in) :: text, shortcut
        procedure(qt_slot) :: slot
        type(QAction) :: a
        a = QAction(text, app%window)
        if (shortcut /= '') call a%setShortcut(shortcut)
        call a%triggered%connect(slot, app)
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

    ! the user's shell, for new tabs
    if (platform() == PLATFORM_WINDOWS) then
        state%shell = 'cmd.exe'
        allocate(state%shell_args(0))
    else
        call get_environment_variable('SHELL', arg, status=stat)
        state%shell = '/bin/sh'
        if (stat == 0 .and. len_trim(arg) > 0) state%shell = trim(arg)
        allocate(state%shell_args(1))
        state%shell_args(1) = '-l'          ! a login shell, like a terminal window
    end if

    ! the program for the first tab: the command line, or the shell
    n = command_argument_count()
    if (n > 0) then
        call get_command_argument(1, arg)
        program_name = trim(arg)
        allocate(args(n - 1))
        do i = 2, n
            call get_command_argument(i, args(i - 1))
        end do
    else
        program_name = state%shell
        args = state%shell_args
    end if

    state%window = QMainWindow()
    call state%window%setWindowTitle('fterm')
    state%tabs = QTabWidget(state%window)
    call state%tabs%setTabsClosable(.true.)
    call state%tabs%setMovable(.true.)
    call state%tabs%setDocumentMode(.true.)          ! no frame around the pages
    call state%window%setCentralWidget(state%tabs)
    call state%tabs%currentChanged%connect(on_current_changed, state)
    call state%tabs%tabCloseRequested%connect(on_close_requested, state)
    allocate(state%list(0))
    state%timer = QTimer(state%window)
    call state%timer%timeout%connect(on_tick, state)
    call state%timer%start(SPIN_MS)

    ! menus: "Ctrl" in a shortcut is Cmd on macOS; elsewhere use Ctrl+Shift
    ! so that Ctrl+C, Ctrl+V, ... still reach the shell
    bar = state%window%menuBar()
    file_menu = bar%addMenu('&File')
    if (platform() == PLATFORM_MACOS) then
        m = 'Ctrl+'
        call add_item(file_menu, state, '&New Tab', m//'T', on_new_tab)
        call add_item(file_menu, state, '&Close Tab', m//'W', on_close_tab)
        call add_item(file_menu, state, 'Ne&xt Tab', 'Ctrl+}', on_next_tab)
        call add_item(file_menu, state, '&Previous Tab', 'Ctrl+{', on_previous_tab)
    else
        m = 'Ctrl+Shift+'
        call add_item(file_menu, state, '&New Tab', m//'T', on_new_tab)
        call add_item(file_menu, state, '&Close Tab', m//'W', on_close_tab)
        call add_item(file_menu, state, 'Ne&xt Tab', 'Ctrl+PgDown', on_next_tab)
        call add_item(file_menu, state, '&Previous Tab', 'Ctrl+PgUp', on_previous_tab)
    end if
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

    call new_tab(state, program_name, args)

    call state%window%show()
    ierr = app%exec()

end program terminal
