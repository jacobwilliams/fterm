!> QtfTerminal -- a Qt widget showing a terminal session.
!>
!> It paints the screen, sends the user's keys to the program, selects and
!> copies text, scrolls back with the wheel, and resizes the terminal with
!> the widget. Built on qt-fortran's QtfWidget (painting and mouse events)
!> and a QtfEventFilter (keys, so that Tab reaches the terminal instead of
!> moving the focus).
!>
!>     term = QtfTerminal(parent)
!>     call term%start('/bin/zsh', [character(len=2) :: '-l'], cwd=project_dir)
!>     call term%sendText('fpm run'//achar(13))
!>     call term%titleChanged%connect(on_title, state)
!>     call term%finished%connect(on_exit, state)        ! exit code
!>
!> A QtfTerminal value is a handle: copies refer to the same terminal.
module fterm_widget

    use iso_fortran_env, only: int32, int64
    use iso_c_binding, only: c_double, c_long_long, c_intptr_t, c_associated
    use qt
    use fterm_screen
    use fterm_session, only: session_t
    use fterm_keys
    use fterm_utf8, only: utf8_encode
    use fterm_pty, only: platform, PLATFORM_MACOS, PLATFORM_WINDOWS, PLATFORM_UNIX
    implicit none
    private

    integer, parameter :: PAD = 2                  !! pixels around the cells
    integer, parameter :: BLINK_MS = 530
    integer, parameter :: EXIT_POLL_MS = 200
    integer, parameter :: MULTI_CLICK_MS = 400
    !> Scrolling a program (mouse wheel reports, or arrow keys on the alternate
    !> screen) waits for its answer to the previous step -- some output -- or
    !> this long. See on_wheel.
    integer, parameter :: WHEEL_ANSWER_MS = 150
    ! Resizing: the program (a shell) is told the size at once when a resize
    ! starts, and the screen then keeps that size until the program's redraw
    ! has arrived, so the redraw is drawn at the width it was made for.
    ! Resizes meanwhile wait; the last one is passed on RESIZE_SETTLE_MS later.
    integer, parameter :: RESIZE_SETTLE_MS = 30    !! quiet time that ends a burst of resizes
    integer, parameter :: REDRAW_WAIT_MS = 100     !! longest wait for the program's redraw
    integer, parameter :: REDRAW_QUIET_MS = 15     !! the redraw is complete after this long without output

    ! selection units
    integer, parameter :: SEL_CHAR = 0, SEL_WORD = 1, SEL_LINE = 2

    !> One painted row: its image, and what it was drawn from.
    type :: row_image_t
        type(QImage) :: img
        integer(int64) :: id = -1                  !! the line's id
        integer :: stamp = -1                      !! term_state%cache_stamp when drawn
        logical :: reverse = .false.               !! reverse video (DECSCNM) when drawn
        integer :: sel1 = 1, sel2 = 0              !! the selected columns when drawn
        type(cell_t), allocatable :: cells(:)
    end type row_image_t

    !> Everything behind a terminal widget. Slots get a pointer to it, so it
    !> lives on the heap and does not move.
    type :: term_state
        type(QtfWidget) :: w
        type(QtfEventFilter) :: filter
        type(session_t) :: session
        type(QSocketNotifier) :: sn
        type(QSocketNotifier) :: wsn              !! (Unix) the terminal can take queued input again
        logical :: have_wsn = .false.
        type(QWinEventNotifier) :: wn
        logical :: have_sn = .false., have_wn = .false.
        type(QTimer) :: blink_timer, exit_timer, resize_timer, redraw_timer
        logical :: awaiting_redraw = .false.       !! the program was told a size; its redraw is due
        integer :: want_rows = 0, want_cols = 0    !! the size the widget has room for
        type(QScrollBar) :: bar                    !! the scrollback position, on the right
        logical :: bar_visible = .true.
        logical :: bar_updating = .false.          !! (set while fterm moves the bar itself)
        type(QSignalString) :: titleChanged
        type(QSignalInt) :: finished
        type(QSignal) :: bell
        logical :: alive = .true.                  !! the widget exists

        ! font and cell size
        type(QFont) :: fonts(0:3)                  !! regular, bold, italic, bold italic
        integer :: cell_w = 8, cell_h = 16, ascent = 12
        !> The font's advance is exactly cell_w pixels, so a run of characters
        !> can be drawn with one drawText; otherwise each is drawn in its cell.
        logical :: exact_runs = .false.

        ! colors (packed 0xRRGGBB)
        integer :: palette(0:255) = 0
        integer :: fg_default = 0, bg_default = 0, cursor_color = 0, sel_bg = 0, sel_fg = -1

        ! state
        logical :: focused = .false., blink_on = .true.
        integer :: view_offset = 0                 !! lines scrolled back
        integer(int64) :: last_pushed = 0
        integer :: wheel_px = 0                    !! trackpad pixels not yet scrolled
        integer(int64) :: wheel_sent = -100000     !! when the last scroll step was sent to the program (ms)
        logical :: wheel_waiting = .false.         !! ... and its answer has not arrived yet
        integer :: wheel_angle = 0                 !! wheel angle (x3 lines) not yet scrolled
        integer :: mouse_down = -1                 !! button being reported to the program (-1: none)
        integer :: last_mouse_row = 0, last_mouse_col = 0

        ! selection, in line ids (see fterm_screen) and columns
        logical :: has_sel = .false., selecting = .false.
        integer :: sel_unit = SEL_CHAR
        integer(int64) :: anchor_line = 0, cur_line = 0
        integer :: anchor_col = 0, cur_col = 0
        integer(int64) :: last_dblclick = -10000

        ! painted rows, kept as images (see paint)
        type(row_image_t), allocatable :: cache(:)
        integer :: cache_stamp = 0                 !! bumped when colors or the font change
        integer :: cache_cols = 0, cache_cell_w = 0, cache_cell_h = 0
        real(c_double) :: cache_dpr = 0
    end type term_state

    !> A terminal widget (a QtfWidget: put it in layouts like any widget).
    type, extends(QtfWidget), public :: QtfTerminal
        type(term_state), pointer :: st => null()
        type(QSignalString) :: titleChanged        !! The program set the window title (OSC 0/2).
        type(QSignalInt) :: finished               !! The program exited: its exit code.
        type(QSignal) :: bell                      !! The program rang the bell.
    contains
        procedure :: start => term_start
        procedure :: sendText => term_sendText
        procedure :: feed => term_feed
        procedure :: setColors => term_setColors
        procedure :: setScrollbackLines => term_setScrollbackLines
        procedure :: setTerminalFont => term_setTerminalFont
        procedure :: clear => term_clear
        procedure :: copy => term_copy
        procedure :: paste => term_paste
        procedure :: selectAll => term_selectAll
        procedure :: selectedText => term_selectedText
        procedure :: scrollToBottom => term_scrollToBottom
        procedure :: setScrollBarVisible => term_setScrollBarVisible
        procedure :: scrollBar => term_scrollBar
        procedure :: isRunning => term_isRunning
        procedure :: isBusy => term_isBusy
        procedure :: exitStatus => term_exitStatus
        procedure :: terminate => term_terminate
        procedure :: rows => term_rows
        procedure :: cols => term_cols
        procedure :: cellWidth => term_cellWidth
        procedure :: cellHeight => term_cellHeight
        procedure :: screenText => term_screenText
        procedure :: title => term_title
        procedure :: processOutput => term_processOutput
    end type QtfTerminal

    !> Constructor: `QtfTerminal([parent])`.
    interface QtfTerminal
        module procedure :: qtfterminal_new
    end interface QtfTerminal

    public :: wheel_lines
    integer, parameter, public :: WHEEL_LINES_PER_NOTCH = 3

contains

    ! ==================================================================
    ! construction

    !> A terminal widget (24 x 80 until it is resized), not yet running anything.
    function qtfterminal_new(parent) result(t)
        class(QWidget), intent(in), optional :: parent   !! the parent widget (none: a top-level window)
        type(QtfTerminal) :: t
        type(term_state), pointer :: st
        type(QFont) :: wf

        allocate(st)
        st%w = QtfWidget(parent)
        call st%session%init(24, 80, 10000)
        call default_colors(st)

        wf = st%w%font()
        call set_font(st, QFontDatabase_fixedFamily(), wf%pointSize)

        call st%w%setCursor(Qt_IBeamCursor)
        call st%w%setFocusPolicy(Qt_StrongFocus)
        st%titleChanged = QSignalString(st%w)
        st%finished = QSignalInt(st%w)
        st%bell = QSignal(st%w)

        call st%w%paintEvent%connect(on_paint, st)
        call st%w%resizeEvent%connect(on_resize, st)
        call st%w%mousePressEvent%connect(on_mouse_press, st)
        call st%w%mouseMoveEvent%connect(on_mouse_move, st)
        call st%w%mouseReleaseEvent%connect(on_mouse_release, st)
        call st%w%mouseDoubleClickEvent%connect(on_mouse_double, st)
        call st%w%wheelEvent%connect(on_wheel, st)
        call st%w%destroyed%connect(on_destroyed, st)

        st%bar = QScrollBar(Qt_Vertical, st%w)
        call st%bar%setFocusPolicy(Qt_NoFocus)     ! clicking it keeps the focus on the terminal
        call st%bar%setSingleStep(1)
        call st%bar%valueChanged%connect(on_bar, st)
        call update_bar(st)

        st%filter = QtfEventFilter(st%w)
        call st%filter%keyPressEvent%connect(on_key, st)
        call st%filter%focusInEvent%connect(on_focus_in, st)
        call st%filter%focusOutEvent%connect(on_focus_out, st)

        st%blink_timer = QTimer(st%w)
        call st%blink_timer%timeout%connect(on_blink, st)
        st%exit_timer = QTimer(st%w)
        call st%exit_timer%timeout%connect(on_exit_poll, st)
        st%resize_timer = QTimer(st%w)
        call st%resize_timer%setSingleShot(.true.)
        call st%resize_timer%timeout%connect(on_resize_settled, st)
        st%redraw_timer = QTimer(st%w)
        call st%redraw_timer%setSingleShot(.true.)
        call st%redraw_timer%timeout%connect(on_redraw_done, st)

        call set_size_hints(st)
        t%QtfWidget = st%w
        t%st => st
        t%titleChanged = st%titleChanged
        t%finished = st%finished
        t%bell = st%bell
    end function qtfterminal_new

    !> xterm-like default colors on a dark background.
    subroutine default_colors(st)
        type(term_state), intent(inout) :: st   !! the terminal's state
        integer, parameter :: base(0:15) = [int(z'000000'), int(z'CD3131'), int(z'0DBC79'), int(z'E5E510'), &
            int(z'2472C8'), int(z'BC3FBC'), int(z'11A8CD'), int(z'E5E5E5'), int(z'666666'), int(z'F14C4C'), &
            int(z'23D18B'), int(z'F5F543'), int(z'3B8EEA'), int(z'D670D6'), int(z'29B8DB'), int(z'FFFFFF')]
        integer, parameter :: level(0:5) = [0, 95, 135, 175, 215, 255]
        integer :: i, r, g, b, v
        st%palette(0:15) = base
        do i = 16, 231
            r = (i - 16) / 36
            g = mod((i - 16) / 6, 6)
            b = mod(i - 16, 6)
            st%palette(i) = pack_rgb(level(r), level(g), level(b))
        end do
        do i = 232, 255
            v = 8 + 10 * (i - 232)
            st%palette(i) = pack_rgb(v, v, v)
        end do
        st%fg_default = int(z'D4D4D4')
        st%bg_default = int(z'1E1E1E')
        st%cursor_color = int(z'D4D4D4')
        st%sel_bg = int(z'264F78')
        st%sel_fg = -1
    end subroutine default_colors

    !> A color as one integer, 0xRRGGBB.
    pure integer function pack_rgb(r, g, b)
        integer, intent(in) :: r, g, b   !! red, green and blue, 0..255
        pack_rgb = ishft(r, 16) + ishft(g, 8) + b
    end function pack_rgb

    !> The QColor of a packed 0xRRGGBB color.
    pure type(QColor) function to_qcolor(rgb)
        integer, intent(in) :: rgb   !! a packed color, 0xRRGGBB
        to_qcolor = QColor(iand(ishft(rgb, -16), 255), iand(ishft(rgb, -8), 255), iand(rgb, 255))
    end function to_qcolor

    !> The packed 0xRRGGBB color of a QColor.
    pure integer function from_qcolor(c)
        type(QColor), intent(in) :: c   !! the color
        from_qcolor = pack_rgb(c%r, c%g, c%b)
    end function from_qcolor

    !> Use font `family` at `size` points, and measure the cells.
    subroutine set_font(st, family, size)
        type(term_state), intent(inout) :: st   !! the terminal's state
        character(len=*), intent(in) :: family   !! the font family
        real(c_double), intent(in) :: size   !! its size in points (<= 0: 12)
        type(QFontMetrics) :: fm
        real(c_double) :: pt
        integer :: k
        pt = size
        if (pt <= 0) pt = 12.0_c_double
        do k = 0, 3
            ! (assigned component by component: no structure constructor with an
            ! allocatable character component, which upsets gfortran)
            st%fonts(k)%family = family
            st%fonts(k)%pointSize = pt
            st%fonts(k)%bold = k == 1 .or. k == 3
            st%fonts(k)%italic = k >= 2
        end do
        st%cache_stamp = st%cache_stamp + 1       ! the painted rows are out of date
        fm = QFontMetrics(st%fonts(0))
        st%cell_w = max(1, fm%horizontalAdvance('M'))
        ! advances are fractional (and horizontalAdvance rounds them): if 64
        ! characters are not exactly 64 cells, runs would drift from the grid
        st%exact_runs = fm%horizontalAdvance(repeat('M', 64)) == 64 * st%cell_w
        st%cell_h = max(1, fm%height())
        st%ascent = fm%ascent()
        call fm%delete()
    end subroutine set_font

    !> The width taken by the scroll bar (0 if hidden).
    integer function bar_width(st)
        type(term_state), intent(in) :: st   !! the terminal's state
        type(QSize) :: hint
        bar_width = 0
        if (.not. st%bar_visible) return
        hint = st%bar%sizeHint()
        bar_width = max(0, hint%width)
    end function bar_width

    !> Room for 80 x 24 cells (and the scroll bar); at least 10 x 2.
    subroutine set_size_hints(st)
        type(term_state), intent(inout) :: st   !! the terminal's state
        call st%w%setSizeHint(80 * st%cell_w + 2 * PAD + bar_width(st), 24 * st%cell_h + 2 * PAD)
        call st%w%setMinimumSizeHint(10 * st%cell_w + 2 * PAD + bar_width(st), 2 * st%cell_h + 2 * PAD)
    end subroutine set_size_hints

    !> Show the scrollback position on the scroll bar: its value runs from 0
    !> (the oldest line at the top) to the scrollback length (the bottom).
    subroutine update_bar(st)
        type(term_state), intent(inout) :: st   !! the terminal's state
        integer :: n
        if (.not. st%alive) return
        associate (scr => st%session%screen)
            n = scr%sb_count
            if (scr%alt) n = 0                     ! full-screen programs: no scrollback view
            st%bar_updating = .true.
            call st%bar%setPageStep(max(1, scr%rows))
            call st%bar%setRange(0, n)
            call st%bar%setValue(n - min(st%view_offset, n))
            st%bar_updating = .false.
        end associate
    end subroutine update_bar

    !> The user moved the scroll bar.
    subroutine on_bar(value, data)
        integer, intent(in) :: value   !! the scroll bar's value (0: the oldest line at the top)
        class(*), intent(inout), optional :: data   !! the terminal's state (a term_state)
        select type (data)
        type is (term_state)
            if (data%bar_updating) return
            if (data%session%screen%alt) return
            data%view_offset = min(max(data%session%screen%sb_count - value, 0), data%session%screen%sb_count)
            call data%w%update()
        end select
    end subroutine on_bar

    ! ==================================================================
    ! the API

    !> Start `program` with `args` (blank-trimmed) in `cwd`, with `env`
    !> ("NAME=VALUE") added to the environment. `stat` is 0 on success;
    !> without `stat` a failure is shown on the screen.
    subroutine term_start(self, program, args, cwd, env, stat)
        class(QtfTerminal), intent(inout) :: self   !! the terminal widget
        character(len=*), intent(in) :: program   !! the program to run
        character(len=*), intent(in), optional :: args(:)   !! its arguments (each trimmed)
        character(len=*), intent(in), optional :: cwd   !! its working directory
        character(len=*), intent(in), optional :: env(:)   !! "NAME=VALUE" items for its environment
        integer, intent(out), optional :: stat   !! 0 on success, else the system's error number
        type(term_state), pointer :: st
        integer :: s
        integer(c_intptr_t) :: h
        if (.not. associated(self%st)) return
        st => self%st
        call stop_watching(st)
        call st%session%start(program, args, cwd, env, s)
        if (present(stat)) stat = s
        if (s /= 0) then
            if (.not. present(stat)) call st%session%feed(achar(13)//achar(10)//achar(27)//'[31mfterm: could not start ' &
                                                         //program//achar(27)//'[0m'//achar(13)//achar(10))
            call st%w%update()
            return
        end if
        h = st%session%pty%notify_handle()
        if (platform() == PLATFORM_WINDOWS) then
            st%wn = QWinEventNotifier(int(h, c_long_long), st%w)
            call st%wn%activated%connect(on_output_win, st)
            st%have_wn = .true.
        else
            st%sn = QSocketNotifier(int(h), QSocketNotifier_Read, st%w)
            call st%sn%activated%connect(on_output, st)
            st%have_sn = .true.
            st%wsn = QSocketNotifier(int(h), QSocketNotifier_Write, st%w)
            call st%wsn%setEnabled(.false.)        ! only while input is queued
            call st%wsn%activated%connect(on_writable, st)
            st%have_wsn = .true.
        end if
        call st%exit_timer%start(EXIT_POLL_MS)
    end subroutine term_start

    !> Send text to the program, as if typed (no translation: use achar(13) for Enter).
    subroutine term_sendText(self, text)
        class(QtfTerminal), intent(inout) :: self   !! the terminal widget
        character(len=*), intent(in) :: text   !! the text (UTF-8)
        if (.not. associated(self%st)) return
        call send(self%st, text)
    end subroutine term_sendText

    !> Show output as if the program had written it (without a program, or for tests).
    subroutine term_feed(self, bytes)
        class(QtfTerminal), intent(inout) :: self   !! the terminal widget
        character(len=*), intent(in) :: bytes   !! output to show
        if (.not. associated(self%st)) return
        call self%st%session%feed(bytes)
        call after_output(self%st)
    end subroutine term_feed

    !> Read the program's pending output now (normally done when it arrives).
    subroutine term_processOutput(self)
        class(QtfTerminal), intent(inout) :: self   !! the terminal widget
        if (.not. associated(self%st)) return
        call read_output(self%st)
    end subroutine term_processOutput

    !> Set the colors: `palette` holds the 16 ANSI colors (fewer: only those
    !> are changed); the others are the default text and background colors,
    !> the cursor and the selection background.
    subroutine term_setColors(self, palette, foreground, background, cursor, selection)
        class(QtfTerminal), intent(inout) :: self   !! the terminal widget
        type(QColor), intent(in), optional :: palette(:)   !! the 16 ANSI colors (or the first of them)
        type(QColor), intent(in), optional :: foreground, background, cursor, selection
            !! text, background, cursor and selection colors
        integer :: i
        if (.not. associated(self%st)) return
        associate (st => self%st)
            if (present(palette)) then
                do i = 1, min(16, size(palette))
                    st%palette(i - 1) = from_qcolor(palette(i))
                end do
            end if
            if (present(foreground)) st%fg_default = from_qcolor(foreground)
            if (present(background)) st%bg_default = from_qcolor(background)
            if (present(cursor)) then
                st%cursor_color = from_qcolor(cursor)
            else if (present(foreground)) then
                st%cursor_color = st%fg_default
            end if
            if (present(selection)) st%sel_bg = from_qcolor(selection)
            st%cache_stamp = st%cache_stamp + 1
            if (st%alive) call st%w%update()
        end associate
    end subroutine term_setColors

    !> Keep `n` lines of scrollback (default 10000).
    subroutine term_setScrollbackLines(self, n)
        class(QtfTerminal), intent(inout) :: self   !! the terminal widget
        integer, intent(in) :: n   !! the number of lines
        if (.not. associated(self%st)) return
        call self%st%session%screen%set_scrollback_limit(n)
        self%st%view_offset = min(self%st%view_offset, self%st%session%screen%sb_count)
        self%st%has_sel = .false.
        call update_bar(self%st)
        if (self%st%alive) call self%st%w%update()
    end subroutine term_setScrollbackLines

    !> Use another font (family '' keeps the current one; size <= 0 keeps it).
    subroutine term_setTerminalFont(self, family, pointSize)
        class(QtfTerminal), intent(inout) :: self   !! the terminal widget
        character(len=*), intent(in), optional :: family   !! the font family ('': keep it)
        real(c_double), intent(in), optional :: pointSize   !! the size in points (<= 0: keep it)
        character(len=:), allocatable :: fam
        real(c_double) :: pt
        if (.not. associated(self%st)) return
        associate (st => self%st)
            fam = st%fonts(0)%family
            pt = st%fonts(0)%pointSize
            if (present(family)) then
                if (len_trim(family) > 0) fam = trim(family)
            end if
            if (present(pointSize)) then
                if (pointSize > 0) pt = pointSize
            end if
            call set_font(st, fam, pt)
            call set_size_hints(st)
            call fit_to_widget(st)
            call st%w%update()
        end associate
    end subroutine term_setTerminalFont

    !> Clear the scrollback and the screen (keeping the cursor's line).
    subroutine term_clear(self)
        class(QtfTerminal), intent(inout) :: self   !! the terminal widget
        if (.not. associated(self%st)) return
        call self%st%session%screen%clear_all()
        self%st%view_offset = 0
        self%st%has_sel = .false.
        call update_bar(self%st)
        if (self%st%alive) call self%st%w%update()
    end subroutine term_clear

    !> Copy the selection to the clipboard.
    subroutine term_copy(self)
        class(QtfTerminal), intent(inout) :: self   !! the terminal widget
        type(QClipboard) :: cb
        if (.not. associated(self%st)) return
        if (.not. self%st%has_sel) return
        cb = QGuiApplication_clipboard()
        call cb%setText(selection_text(self%st))
    end subroutine term_copy

    !> Paste the clipboard (bracketed if the program asked for it).
    subroutine term_paste(self)
        class(QtfTerminal), intent(inout) :: self   !! the terminal widget
        if (.not. associated(self%st)) return
        call paste_from(self%st, QClipboard_Clipboard)
    end subroutine term_paste

    !> Select everything (the scrollback and the screen).
    subroutine term_selectAll(self)
        class(QtfTerminal), intent(inout) :: self   !! the terminal widget
        if (.not. associated(self%st)) return
        associate (st => self%st, scr => self%st%session%screen)
            st%has_sel = .true.
            st%sel_unit = SEL_CHAR
            st%anchor_line = scr%first_line_id()
            st%anchor_col = 1
            st%cur_line = scr%last_line_id()
            st%cur_col = scr%cols
            if (st%alive) call st%w%update()
        end associate
    end subroutine term_selectAll

    !> The selected text ('' if none).
    function term_selectedText(self) result(s)
        class(QtfTerminal), intent(in) :: self   !! the terminal widget
        character(len=:), allocatable :: s
        s = ''
        if (.not. associated(self%st)) return
        if (self%st%has_sel) s = selection_text(self%st)
    end function term_selectedText

    !> Show the bottom of the output (leave the scrollback).
    subroutine term_scrollToBottom(self)
        class(QtfTerminal), intent(inout) :: self   !! the terminal widget
        if (.not. associated(self%st)) return
        self%st%view_offset = 0
        call update_bar(self%st)
        if (self%st%alive) call self%st%w%update()
    end subroutine term_scrollToBottom

    !> Show (default) or hide the scroll bar.
    subroutine term_setScrollBarVisible(self, visible)
        class(QtfTerminal), intent(inout) :: self   !! the terminal widget
        logical, intent(in) :: visible   !! show the scroll bar
        if (.not. associated(self%st)) return
        self%st%bar_visible = visible
        call set_size_hints(self%st)
        call fit_to_widget(self%st)
        call self%st%w%update()
    end subroutine term_setScrollBarVisible

    !> The scroll bar (e.g. to style it).
    function term_scrollBar(self) result(bar)
        class(QtfTerminal), intent(in) :: self   !! the terminal widget
        type(QScrollBar) :: bar
        if (associated(self%st)) bar = self%st%bar
    end function term_scrollBar

    !> True while the started program runs.
    logical function term_isRunning(self)
        class(QtfTerminal), intent(in) :: self   !! the terminal widget
        term_isRunning = .false.
        if (associated(self%st)) term_isRunning = self%st%session%is_running()
    end function term_isRunning

    !> True while the program runs another in the foreground: a shell is
    !> running a command rather than waiting at its prompt. Poll it (there
    !> is no signal: the system does not tell). Always false on Windows.
    logical function term_isBusy(self)
        class(QtfTerminal), intent(in) :: self   !! the terminal widget
        term_isBusy = .false.
        if (associated(self%st)) term_isBusy = self%st%session%busy()
    end function term_isBusy

    !> The program's exit code, once it has finished.
    integer function term_exitStatus(self)
        class(QtfTerminal), intent(in) :: self   !! the terminal widget
        term_exitStatus = 0
        if (associated(self%st)) term_exitStatus = self%st%session%exit_status
    end function term_exitStatus

    !> End the program (it gets a hang-up, as when a terminal window closes).
    subroutine term_terminate(self)
        class(QtfTerminal), intent(inout) :: self   !! the terminal widget
        if (.not. associated(self%st)) return
        call self%st%session%pty%kill()
    end subroutine term_terminate

    !> The number of rows of the terminal.
    integer function term_rows(self)
        class(QtfTerminal), intent(in) :: self   !! the terminal widget
        term_rows = 0
        if (associated(self%st)) term_rows = self%st%session%screen%rows
    end function term_rows

    !> The number of columns of the terminal.
    integer function term_cols(self)
        class(QtfTerminal), intent(in) :: self   !! the terminal widget
        term_cols = 0
        if (associated(self%st)) term_cols = self%st%session%screen%cols
    end function term_cols

    !> The width of a character cell, in pixels.
    integer function term_cellWidth(self)
        class(QtfTerminal), intent(in) :: self   !! the terminal widget
        term_cellWidth = 0
        if (associated(self%st)) term_cellWidth = self%st%cell_w
    end function term_cellWidth

    !> The height of a character cell (a row), in pixels.
    integer function term_cellHeight(self)
        class(QtfTerminal), intent(in) :: self   !! the terminal widget
        term_cellHeight = 0
        if (associated(self%st)) term_cellHeight = self%st%cell_h
    end function term_cellHeight

    !> The screen's text (rows separated by LF).
    function term_screenText(self) result(s)
        class(QtfTerminal), intent(in) :: self   !! the terminal widget
        character(len=:), allocatable :: s
        s = ''
        if (associated(self%st)) s = self%st%session%screen%text()
    end function term_screenText

    !> The window title the program set.
    function term_title(self) result(s)
        class(QtfTerminal), intent(in) :: self   !! the terminal widget
        character(len=:), allocatable :: s
        s = ''
        if (associated(self%st)) s = self%st%session%screen%title
    end function term_title

    ! ==================================================================
    ! output

    !> Stop watching the pseudo-terminal (its output and its input) and delete the notifiers.
    subroutine stop_watching(st)
        type(term_state), intent(inout) :: st   !! the terminal's state
        if (st%have_sn) then
            call st%sn%setEnabled(.false.)
            call st%sn%deleteLater()
            st%have_sn = .false.
        end if
        if (st%have_wn) then
            call st%wn%setEnabled(.false.)
            call st%wn%deleteLater()
            st%have_wn = .false.
        end if
        if (st%have_wsn) then
            call st%wsn%setEnabled(.false.)
            call st%wsn%deleteLater()
            st%have_wsn = .false.
        end if
    end subroutine stop_watching

    !> Send bytes to the program. They are queued if it is not reading now;
    !> then the terminal is watched until it can take them.
    subroutine send(st, bytes)
        type(term_state), intent(inout) :: st   !! the terminal's state
        character(len=*), intent(in) :: bytes   !! the bytes
        call st%session%send(bytes)
        call watch_writes(st)
    end subroutine send

    !> Watch for the terminal taking input exactly while input is queued.
    subroutine watch_writes(st)
        type(term_state), intent(inout) :: st   !! the terminal's state
        if (st%have_wsn) call st%wsn%setEnabled(st%session%pending())
    end subroutine watch_writes

    !> The terminal can take input again: send what is queued.
    subroutine on_writable(socket, data)
        integer, intent(in) :: socket   !! the descriptor (unused)
        class(*), intent(inout), optional :: data   !! the terminal's state (a term_state)
        select type (data)
        type is (term_state)
            call data%session%flush()
            call watch_writes(data)
        end select
    end subroutine on_writable

    !> Read what the program wrote, and show it.
    subroutine read_output(st)
        type(term_state), intent(inout) :: st   !! the terminal's state
        if (st%session%pump()) then
            st%wheel_waiting = .false.             ! (the program answered a scroll step)
            call after_output(st)
            if (st%awaiting_redraw) call st%redraw_timer%start(REDRAW_QUIET_MS)
        end if
        call watch_writes(st)                  ! (pump sends queued input too)
        if (st%session%pty%closed) then
            ! the output has ended: stop watching (the descriptor stays readable)
            if (st%have_sn) call st%sn%setEnabled(.false.)
            if (st%have_wn) call st%wn%setEnabled(.false.)
            call check_finished(st)
        end if
    end subroutine read_output

    !> After the screen changed: signals, scrollback position, repaint.
    subroutine after_output(st)
        type(term_state), intent(inout) :: st   !! the terminal's state
        integer :: pushed, k
        associate (scr => st%session%screen)
            if (scr%title_changed) then
                scr%title_changed = .false.
                call st%titleChanged%emit(scr%title)
            end if
            if (scr%bells > 0) then
                do k = 1, min(scr%bells, 1)
                    call st%bell%emit()
                end do
                scr%bells = 0
            end if
            ! keep a scrolled-back view on the same lines
            pushed = int(scr%sb_pushed - st%last_pushed)
            st%last_pushed = scr%sb_pushed
            if (st%view_offset > 0) st%view_offset = min(st%view_offset + pushed, scr%sb_count)
            if (st%alive) then
                call st%w%setMouseTracking(scr%mouse_mode == MOUSE_ANY)
                call update_bar(st)
                st%blink_on = .true.
                call st%w%update()
            end if
        end associate
    end subroutine after_output

    !> If the program has exited: read its last output, stop watching, and emit `finished`.
    subroutine check_finished(st)
        type(term_state), intent(inout) :: st   !! the terminal's state
        if (st%session%check_exit()) then
            call after_output(st)
            call st%exit_timer%stop()
            call stop_watching(st)
            call st%session%close()
            call st%finished%emit(st%session%exit_status)
        end if
    end subroutine check_finished

    !> QSocketNotifier slot (Unix): the program wrote something.
    subroutine on_output(socket, data)
        integer, intent(in) :: socket   !! the descriptor (unused)
        class(*), intent(inout), optional :: data   !! the terminal's state (a term_state)
        select type (data)
        type is (term_state)
            call read_output(data)
        end select
    end subroutine on_output

    !> QWinEventNotifier slot (Windows): the overlapped read completed.
    subroutine on_output_win(data)
        class(*), intent(inout), optional :: data   !! the terminal's state (a term_state)
        select type (data)
        type is (term_state)
            call read_output(data)
        end select
    end subroutine on_output_win

    !> Timer slot: read any output and check whether the program has exited.
    subroutine on_exit_poll(data)
        class(*), intent(inout), optional :: data   !! the terminal's state (a term_state)
        select type (data)
        type is (term_state)
            if (data%session%pump()) call after_output(data)
            call check_finished(data)
        end select
    end subroutine on_exit_poll

    !> The widget is being destroyed: release the row images and end the program.
    subroutine on_destroyed(data)
        class(*), intent(inout), optional :: data   !! the terminal's state (a term_state)
        select type (data)
        type is (term_state)
            data%alive = .false.
            call clear_row_cache(data)
            data%have_sn = .false.
            data%have_wn = .false.
            data%have_wsn = .false.
            call data%session%close()
        end select
    end subroutine on_destroyed

    ! ==================================================================
    ! size

    !> The widget's size changed (or the font, or the scroll bar): size the screen to it.
    subroutine fit_to_widget(st)
        type(term_state), intent(inout) :: st   !! the terminal's state
        integer :: bw
        bw = bar_width(st)
        call st%bar%setVisible(st%bar_visible)
        if (st%bar_visible) call st%bar%setGeometry(QRect(st%w%width() - bw, 0, bw, st%w%height()))
        st%want_cols = max(2, (st%w%width() - bw - 2 * PAD) / st%cell_w)
        st%want_rows = max(1, (st%w%height() - 2 * PAD) / st%cell_h)
        if (st%awaiting_redraw) return         ! after the program's redraw (on_redraw_done)
        call apply_size(st)
    end subroutine fit_to_widget

    !> Resize the screen to the wanted size, and tell the program: at once
    !> after a quiet spell, else when the burst of resizes ends.
    subroutine apply_size(st)
        type(term_state), intent(inout) :: st   !! the terminal's state
        logical :: burst
        type(mark_t) :: ends(2)
        associate (rows => st%want_rows, cols => st%want_cols)
            if (rows /= st%session%screen%rows .or. cols /= st%session%screen%cols) then
                ! the selection's ends move with their text as it is reflowed
                ends = [mark_t(st%anchor_line, st%anchor_col), mark_t(st%cur_line, st%cur_col)]
                call st%session%resize(rows, cols, notify=.false., marks=ends)
                st%anchor_line = ends(1)%line
                st%anchor_col = ends(1)%col
                st%cur_line = ends(2)%line
                st%cur_col = ends(2)%col
                st%view_offset = min(st%view_offset, st%session%screen%sb_count)
                call update_bar(st)
            end if
        end associate
        if (.not. st%session%is_running()) return
        burst = st%resize_timer%isActive()
        call st%resize_timer%start(RESIZE_SETTLE_MS)
        if (.not. burst) call tell_size(st)
    end subroutine apply_size

    !> Tell the program the screen's size, and wait for its redraw.
    subroutine tell_size(st)
        type(term_state), intent(inout) :: st   !! the terminal's state
        associate (ses => st%session)
            if (ses%told_rows == ses%screen%rows .and. ses%told_cols == ses%screen%cols) return
            call ses%notify_size()
        end associate
        st%awaiting_redraw = .true.
        call st%redraw_timer%start(REDRAW_WAIT_MS)
    end subroutine tell_size

    !> A burst of resizes has ended: tell the program the final size.
    subroutine on_resize_settled(data)
        class(*), intent(inout), optional :: data   !! the terminal's state (a term_state)
        select type (data)
        type is (term_state)
            if (.not. data%awaiting_redraw) call tell_size(data)
        end select
    end subroutine on_resize_settled

    !> The program's redraw has arrived (or it did not redraw): resizes may go on.
    subroutine on_redraw_done(data)
        class(*), intent(inout), optional :: data   !! the terminal's state (a term_state)
        select type (data)
        type is (term_state)
            data%awaiting_redraw = .false.
            if (data%want_rows /= data%session%screen%rows .or. data%want_cols /= data%session%screen%cols) then
                call apply_size(data)
                call data%w%update()
            else if (.not. data%resize_timer%isActive()) then
                call tell_size(data)           ! (a size that changed while waiting, then changed back)
            end if
        end select
    end subroutine on_redraw_done

    !> Resize slot: size the terminal to the widget.
    subroutine on_resize(event, data)
        type(QResizeEvent), intent(in) :: event   !! the resize event (unused: the widget's size is read)
        class(*), intent(inout), optional :: data   !! the terminal's state (a term_state)
        select type (data)
        type is (term_state)
            call fit_to_widget(data)
            call data%w%update()
        end select
    end subroutine on_resize

    ! ==================================================================
    ! painting

    !> The packed colors a cell is drawn with.
    subroutine cell_colors(st, c, fg, bg)
        type(term_state), intent(in) :: st   !! the terminal's state
        type(cell_t), intent(in) :: c   !! the cell
        integer, intent(out) :: fg, bg   !! its text and background colors, packed
        integer :: t, dfg, dbg
        dfg = st%fg_default
        dbg = st%bg_default
        if (st%session%screen%reverse_video) then
            dfg = st%bg_default
            dbg = st%fg_default
        end if
        fg = resolve(c%fg, dfg)
        if (iand(c%attr, ATTR_BOLD) /= 0 .and. c%fg >= 0 .and. c%fg < 8) fg = st%palette(c%fg + 8)
        bg = resolve(c%bg, dbg)
        if (iand(c%attr, ATTR_INVERSE) /= 0) then
            t = fg
            fg = bg
            bg = t
        end if
        if (iand(c%attr, ATTR_FAINT) /= 0) fg = blend(fg, bg)
        if (iand(c%attr, ATTR_INVISIBLE) /= 0) fg = bg
    contains
        !> A cell color (default, indexed or RGB) as a packed color.
        integer function resolve(color, default)
            integer(int32), intent(in) :: color   !! a cell color: COLOR_DEFAULT, an index, or COLOR_RGB + rgb
            integer, intent(in) :: default   !! the packed color for COLOR_DEFAULT
            integer :: r, g, b
            if (color == COLOR_DEFAULT) then
                resolve = default
            else if (color >= COLOR_RGB) then
                call color_rgb_value(color, r, g, b)
                resolve = pack_rgb(r, g, b)
            else
                resolve = st%palette(min(max(color, 0), 255))
            end if
        end function resolve
    end subroutine cell_colors

    !> The color halfway between two packed colors (for faint text).
    pure integer function blend(a, b)
        integer, intent(in) :: a, b   !! packed colors
        blend = pack_rgb((iand(ishft(a, -16), 255) + iand(ishft(b, -16), 255)) / 2, &
                         (iand(ishft(a, -8), 255) + iand(ishft(b, -8), 255)) / 2, &
                         (iand(a, 255) + iand(b, 255)) / 2)
    end function blend

    !> The selection, ordered and expanded to its unit (words, lines).
    subroutine sel_range(st, l1, c1, l2, c2)
        type(term_state), intent(in) :: st   !! the terminal's state
        integer(int64), intent(out) :: l1, l2   !! the first and last line ids
        integer, intent(out) :: c1, c2   !! the first column on l1, the last on l2
        type(cell_t), allocatable :: cells(:)
        integer :: a, b
        logical :: ok
        if (st%anchor_line < st%cur_line .or. (st%anchor_line == st%cur_line .and. st%anchor_col <= st%cur_col)) then
            l1 = st%anchor_line
            c1 = st%anchor_col
            l2 = st%cur_line
            c2 = st%cur_col
        else
            l1 = st%cur_line
            c1 = st%cur_col
            l2 = st%anchor_line
            c2 = st%anchor_col
        end if
        select case (st%sel_unit)
        case (SEL_LINE)
            c1 = 1
            c2 = st%session%screen%cols
        case (SEL_WORD)
            allocate(cells(st%session%screen%cols))
            call st%session%screen%line_by_id(l1, cells, ok)
            call word_at(cells, c1, a, b)
            c1 = a
            call st%session%screen%line_by_id(l2, cells, ok)
            call word_at(cells, c2, a, b)
            c2 = b
        end select
    end subroutine sel_range

    !> The word around column `col` (a, b): letters, digits and path characters.
    subroutine word_at(cells, col, a, b)
        type(cell_t), intent(in) :: cells(:)   !! the line
        integer, intent(in) :: col   !! a column in the word
        integer, intent(out) :: a, b   !! the word's first and last columns
        a = min(max(col, 1), size(cells))
        b = a
        if (.not. is_word(cells(a))) return
        do while (a > 1)
            if (.not. is_word(cells(a - 1))) exit
            a = a - 1
        end do
        do while (b < size(cells))
            if (.not. is_word(cells(b + 1))) exit
            b = b + 1
        end do
    contains
        !> True for a character that is part of a word when double-clicking.
        logical function is_word(c)
            type(cell_t), intent(in) :: c   !! the cell
            if (iand(c%attr, ATTR_WIDE_CONT) /= 0) then
                is_word = .true.
            else if (c%ch > 127) then
                is_word = .true.
            else
                is_word = index('ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789_-./~:+@%#', &
                                achar(c%ch)) > 0
            end if
        end function is_word
    end subroutine word_at

    !> Paint slot.
    subroutine on_paint(painter, data)
        type(QPainter), intent(inout) :: painter   !! active on the widget
        class(*), intent(inout), optional :: data   !! the terminal's state (a term_state)
        select type (data)
        type is (term_state)
            call paint(data, painter)
        end select
    end subroutine on_paint

    !> The selected columns of line `id` (c1 > c2 if none).
    subroutine row_selection(st, id, c1, c2)
        type(term_state), intent(in) :: st   !! the terminal's state
        integer(int64), intent(in) :: id   !! the line's id
        integer, intent(out) :: c1, c2   !! the selected columns
        integer(int64) :: l1, l2
        integer :: a, b
        c1 = 1
        c2 = 0
        if (.not. st%has_sel) return
        call sel_range(st, l1, a, l2, b)
        if (id < l1 .or. id > l2) return
        c1 = 1
        c2 = st%session%screen%cols
        if (id == l1) c1 = a
        if (id == l2) c2 = b
    end subroutine row_selection

    !> Forget the cached row images (they are drawn again when next shown).
    subroutine clear_row_cache(st)
        type(term_state), intent(inout) :: st   !! the terminal's state
        integer :: k
        if (.not. allocated(st%cache)) return
        do k = 1, size(st%cache)
            if (c_associated(st%cache(k)%img%ptr)) call st%cache(k)%img%delete()
        end do
        deallocate(st%cache)
    end subroutine clear_row_cache

    !> Paint the terminal. Each row is drawn once into an image and kept, keyed
    !> by its line id (which stays with the line as it scrolls): a frame
    !> draws text only for the rows whose cells, selection or look changed,
    !> and copies the others. The cursor is drawn on top, every frame.
    !>
    !> Slot `mod(id, rows) + 1` holds line `id`: the rows shown have
    !> consecutive ids, so they never share a slot, and a line scrolling in
    !> takes the slot of one that scrolled out. Images are made at the
    !> screen's pixel ratio (2 on Retina displays), so text stays sharp.
    subroutine paint(st, p)
        type(term_state), intent(inout) :: st   !! the terminal's state
        type(QPainter), intent(inout) :: p   !! active on the widget
        type(cell_t), allocatable :: cells(:)
        type(QPainter) :: ip
        integer(int64) :: top_id, id, cursor_id
        integer :: r, k, x, y, cols, rows, cursor_row, w, sel1, sel2, bg, width_px, height_px, cw
        real(c_double) :: dpr
        logical :: ok, fresh

        associate (scr => st%session%screen)
            rows = scr%rows
            cols = scr%cols
            bg = merge(st%fg_default, st%bg_default, scr%reverse_video)
            dpr = max(1.0_c_double, st%w%devicePixelRatio())
            width_px = cols * st%cell_w
            height_px = st%cell_h

            ! a new size, font or pixel ratio: new images
            if (allocated(st%cache)) then
                if (size(st%cache) /= rows .or. st%cache_cols /= cols .or. st%cache_cell_w /= st%cell_w .or. &
                    st%cache_cell_h /= st%cell_h .or. st%cache_dpr /= dpr) call clear_row_cache(st)
            end if
            if (.not. allocated(st%cache)) then
                allocate(st%cache(rows))
                st%cache_cols = cols
                st%cache_cell_w = st%cell_w
                st%cache_cell_h = st%cell_h
                st%cache_dpr = dpr
            end if

            ! the margins (the rows cover the rest)
            cw = st%w%width()
            call p%fillRect(0, 0, cw, PAD, to_qcolor(bg))
            call p%fillRect(0, PAD, PAD, rows * st%cell_h, to_qcolor(bg))
            call p%fillRect(PAD + width_px, PAD, max(0, cw - PAD - width_px), rows * st%cell_h, to_qcolor(bg))
            call p%fillRect(0, PAD + rows * st%cell_h, cw, max(0, st%w%height() - PAD - rows * st%cell_h), &
                            to_qcolor(bg))

            allocate(cells(cols))
            top_id = scr%view_top_id(st%view_offset)
            do r = 1, rows
                id = top_id + r - 1
                y = PAD + (r - 1) * st%cell_h
                call scr%line_by_id(id, cells, ok)
                if (.not. ok) then
                    call p%fillRect(PAD, y, width_px, height_px, to_qcolor(bg))
                    cycle
                end if
                call row_selection(st, id, sel1, sel2)
                k = int(modulo(id, int(rows, int64))) + 1
                associate (e => st%cache(k))
                    fresh = c_associated(e%img%ptr) .and. e%id == id .and. e%stamp == st%cache_stamp .and. &
                            (e%reverse .eqv. scr%reverse_video) .and. e%sel1 == sel1 .and. e%sel2 == sel2
                    if (fresh) fresh = all(e%cells%ch == cells%ch) .and. all(e%cells%attr == cells%attr) .and. &
                                       all(e%cells%fg == cells%fg) .and. all(e%cells%bg == cells%bg) .and. &
                                       all(e%cells%mark1 == cells%mark1) .and. all(e%cells%mark2 == cells%mark2)
                    if (.not. fresh) then
                        if (.not. c_associated(e%img%ptr)) &
                            e%img = QImage(max(1, nint(width_px * dpr)), max(1, nint(height_px * dpr)))
                        call e%img%fill(to_qcolor(bg))
                        ip = QPainter(e%img)
                        call ip%scale(dpr, dpr)
                        call draw_row(st, ip, cells, sel1, sel2, 0, 0)
                        call ip%end()
                        e%id = id
                        e%stamp = st%cache_stamp
                        e%reverse = scr%reverse_video
                        e%sel1 = sel1
                        e%sel2 = sel2
                        e%cells = cells
                    end if
                    call p%drawImage(PAD, y, width_px, height_px, e%img)
                end associate
            end do

            ! the cursor
            cursor_id = scr%sb_dropped + scr%sb_count + scr%row
            cursor_row = int(cursor_id - top_id) + 1
            if (scr%cursor_visible .and. cursor_row >= 1 .and. cursor_row <= rows) then
                x = PAD + (scr%col - 1) * st%cell_w
                y = PAD + (cursor_row - 1) * st%cell_h
                w = st%cell_w
                if (iand(scr%lines(scr%row)%cells(scr%col)%attr, ATTR_WIDE) /= 0) w = 2 * st%cell_w
                call p%setPen(to_qcolor(st%cursor_color))
                if (.not. st%focused) then
                    call p%drawLine(x, y, x + w - 1, y)
                    call p%drawLine(x, y + st%cell_h - 1, x + w - 1, y + st%cell_h - 1)
                    call p%drawLine(x, y, x, y + st%cell_h - 1)
                    call p%drawLine(x + w - 1, y, x + w - 1, y + st%cell_h - 1)
                else if (st%blink_on) then
                    select case (scr%cursor_shape)
                    case (3, 4)                    ! underline
                        call p%fillRect(x, y + st%cell_h - 2, w, 2, to_qcolor(st%cursor_color))
                    case (5, 6)                    ! bar
                        call p%fillRect(x, y, 2, st%cell_h, to_qcolor(st%cursor_color))
                    case default                   ! block, with the character in the background color
                        call p%fillRect(x, y, w, st%cell_h, to_qcolor(st%cursor_color))
                        associate (cc => scr%lines(scr%row)%cells(scr%col))
                            if (cc%ch > 32 .and. iand(cc%attr, ATTR_WIDE_CONT) == 0) then
                                call p%setFont(st%fonts(font_index(cc)))
                                call p%setPen(to_qcolor(bg))
                                call p%drawText(x, y + st%ascent, cell_string(cc))
                            end if
                        end associate
                    end select
                end if
            end if
        end associate
    end subroutine paint

    !> The font for a cell: 0 regular, 1 bold, 2 italic, 3 bold italic.
    pure integer function font_index(cell)
        type(cell_t), intent(in) :: cell   !! the cell
        font_index = 0
        if (iand(cell%attr, ATTR_BOLD) /= 0) font_index = 1
        if (iand(cell%attr, ATTR_ITALIC) /= 0) font_index = font_index + 2
    end function font_index

    !> Draw one line of cells with painter `p`, its top-left corner at
    !> (x0, y0); columns sel1..sel2 are selected. The background is assumed
    !> filled with the default color already.
    subroutine draw_row(st, p, cells, sel1, sel2, x0, y0)
        type(term_state), intent(in) :: st   !! the terminal's state
        type(QPainter), intent(inout) :: p   !! the painter (on the widget or a row image)
        type(cell_t), intent(in) :: cells(:)   !! the line
        integer, intent(in) :: sel1, sel2, x0, y0   !! the selected columns, and the row's top-left corner
        integer :: fgs(size(cells)), bgs(size(cells))
        integer :: c, c0, k, x, cols, cur_font, dbg
        character(len=:), allocatable :: run

        cols = size(cells)
        dbg = merge(st%fg_default, st%bg_default, st%session%screen%reverse_video)
        do c = 1, cols
            call cell_colors(st, cells(c), fgs(c), bgs(c))
            if (c >= sel1 .and. c <= sel2) then
                bgs(c) = st%sel_bg
                if (st%sel_fg >= 0) fgs(c) = st%sel_fg
            end if
        end do
        ! a wide character's second cell takes the colors of its first
        do c = 2, cols
            if (iand(cells(c)%attr, ATTR_WIDE_CONT) /= 0) then
                fgs(c) = fgs(c - 1)
                bgs(c) = bgs(c - 1)
            end if
        end do

        ! backgrounds, in runs
        c = 1
        do while (c <= cols)
            c0 = c
            do while (c < cols)
                if (bgs(c + 1) /= bgs(c0)) exit
                c = c + 1
            end do
            if (bgs(c0) /= dbg) &
                call p%fillRect(x0 + (c0 - 1) * st%cell_w, y0, (c - c0 + 1) * st%cell_w, st%cell_h, to_qcolor(bgs(c0)))
            c = c + 1
        end do

        ! text, in runs of ASCII with the same look; other characters one by one
        cur_font = -1
        c = 1
        do while (c <= cols)
            if (iand(cells(c)%attr, ATTR_WIDE_CONT) /= 0 .or. &
                (cells(c)%ch == 32 .and. cells(c)%mark1 == 0) .or. cells(c)%ch == 0) then
                call decorate(c, c)
                c = c + 1
                cycle
            end if
            k = font_index(cells(c))
            if (k /= cur_font) then
                call p%setFont(st%fonts(k))
                cur_font = k
            end if
            call p%setPen(to_qcolor(fgs(c)))
            x = x0 + (c - 1) * st%cell_w
            if (cells(c)%ch < 128 .and. cells(c)%mark1 == 0) then
                c0 = c
                do while (c < cols)
                    if (.not. same_run(c0, c + 1)) exit
                    c = c + 1
                end do
                if (st%exact_runs) then
                    run = repeat(' ', c - c0 + 1)
                    do k = c0, c
                        run(k - c0 + 1:k - c0 + 1) = achar(cells(k)%ch)
                    end do
                    call p%drawText(x, y0 + st%ascent, run)
                else
                    do k = c0, c
                        if (cells(k)%ch /= 32) &
                            call p%drawText(x0 + (k - 1) * st%cell_w, y0 + st%ascent, achar(cells(k)%ch))
                    end do
                end if
                call decorate(c0, c)
            else
                call p%drawText(x, y0 + st%ascent, cell_string(cells(c)))
                call decorate(c, c)
            end if
            c = c + 1
        end do
    contains
        !> True if cell `b` can be drawn in the same drawText call as cell `a`.
        logical function same_run(a, b)
            integer, intent(in) :: a, b   !! columns
            same_run = cells(b)%ch >= 32 .and. cells(b)%ch < 128 .and. cells(b)%mark1 == 0 .and. &
                       iand(cells(b)%attr, ATTR_WIDE_CONT) == 0 .and. fgs(b) == fgs(a) .and. &
                       font_index(cells(b)) == font_index(cells(a)) .and. &
                       iand(cells(b)%attr, ATTR_UNDERLINE + ATTR_STRIKE) == &
                       iand(cells(a)%attr, ATTR_UNDERLINE + ATTR_STRIKE)
        end function same_run
        !> Underline and strike-through lines under cells a..b.
        subroutine decorate(a, b)
            integer, intent(in) :: a, b   !! the first and last column
            integer :: x1, x2, yy
            if (iand(cells(a)%attr, ATTR_UNDERLINE + ATTR_STRIKE) == 0) return
            x1 = x0 + (a - 1) * st%cell_w
            x2 = x0 + b * st%cell_w - 1
            if (iand(cells(a)%attr, ATTR_WIDE) /= 0) x2 = x2 + st%cell_w
            call p%setPen(to_qcolor(fgs(a)))
            if (iand(cells(a)%attr, ATTR_UNDERLINE) /= 0) then
                yy = y0 + min(st%ascent + 2, st%cell_h - 1)
                call p%drawLine(x1, yy, x2, yy)
            end if
            if (iand(cells(a)%attr, ATTR_STRIKE) /= 0) then
                yy = y0 + st%cell_h / 2
                call p%drawLine(x1, yy, x2, yy)
            end if
        end subroutine decorate
    end subroutine draw_row

    !> A cell's character and combining marks, as UTF-8.
    function cell_string(c) result(s)
        type(cell_t), intent(in) :: c   !! the cell
        character(len=:), allocatable :: s
        s = utf8_encode(c%ch)
        if (c%mark1 /= 0) s = s // utf8_encode(c%mark1)
        if (c%mark2 /= 0) s = s // utf8_encode(c%mark2)
    end function cell_string

    ! ==================================================================
    ! keys and focus

    !> fterm's modifier bits from Qt's. On macOS Qt reports Cmd as Control
    !> and the Control key as Meta.
    integer function key_mods(qmods)
        integer, intent(in) :: qmods   !! Qt keyboard modifiers
        key_mods = 0
        if (iand(qmods, Qt_ShiftModifier) /= 0) key_mods = ior(key_mods, MOD_SHIFT)
        if (iand(qmods, Qt_AltModifier) /= 0) key_mods = ior(key_mods, MOD_ALT)
        if (iand(qmods, Qt_KeypadModifier) /= 0) key_mods = ior(key_mods, MOD_KEYPAD)
        if (platform() == PLATFORM_MACOS) then
            if (iand(qmods, Qt_MetaModifier) /= 0) key_mods = ior(key_mods, MOD_CTRL)
            if (iand(qmods, Qt_ControlModifier) /= 0) key_mods = ior(key_mods, MOD_META)
        else
            if (iand(qmods, Qt_ControlModifier) /= 0) key_mods = ior(key_mods, MOD_CTRL)
            if (iand(qmods, Qt_MetaModifier) /= 0) key_mods = ior(key_mods, MOD_META)
        end if
    end function key_mods

    !> Key slot (an event filter, so that Tab reaches the terminal).
    subroutine on_key(event, data)
        type(QKeyEvent), intent(in) :: event   !! the key event
        class(*), intent(inout), optional :: data   !! the terminal's state (a term_state)
        select type (data)
        type is (term_state)
            call key_press(data, event)
        end select
    end subroutine on_key

    !> A key press: copy and paste shortcuts, scrolling the view, or the bytes the key sends to the program.
    subroutine key_press(st, event)
        type(term_state), intent(inout) :: st   !! the terminal's state
        type(QKeyEvent), intent(in) :: event   !! the key event
        integer :: key, mods
        character(len=:), allocatable :: text, bytes
        logical :: mac, copy_key, paste_key

        key = event%key()
        mods = key_mods(event%modifiers())
        text = event%text()
        mac = platform() == PLATFORM_MACOS

        ! copy and paste: Cmd+C / Cmd+V on macOS, Ctrl+Shift+C / Ctrl+Shift+V elsewhere
        if (mac) then
            copy_key = iand(mods, MOD_META) /= 0 .and. iand(mods, MOD_CTRL) == 0 .and. key == 67
            paste_key = iand(mods, MOD_META) /= 0 .and. iand(mods, MOD_CTRL) == 0 .and. key == 86
        else
            copy_key = iand(mods, MOD_CTRL + MOD_SHIFT) == MOD_CTRL + MOD_SHIFT .and. key == 67
            paste_key = (iand(mods, MOD_CTRL + MOD_SHIFT) == MOD_CTRL + MOD_SHIFT .and. key == 86) .or. &
                        (iand(mods, MOD_SHIFT) /= 0 .and. key == KEY_INSERT)
        end if
        if (copy_key) then
            if (st%has_sel) call set_clipboard(st, QClipboard_Clipboard)
            call event%accept()
            return
        end if
        if (paste_key) then
            call paste_from(st, QClipboard_Clipboard)
            call event%accept()
            return
        end if
        ! Shift+PgUp / Shift+PgDn scroll the view
        if (iand(mods, MOD_SHIFT) /= 0 .and. (key == KEY_PAGEUP .or. key == KEY_PAGEDOWN) .and. &
            .not. st%session%screen%alt) then
            if (key == KEY_PAGEUP) then
                call scroll_view(st, st%session%screen%rows - 1)
            else
                call scroll_view(st, -(st%session%screen%rows - 1))
            end if
            call event%accept()
            return
        end if
        ! Cmd combinations on macOS belong to the application (menus, shortcuts)
        if (mac .and. iand(mods, MOD_META) /= 0) return
        ! macOS: Option types special characters, it is not Meta
        if (mac .and. iand(mods, MOD_ALT) /= 0 .and. len(text) > 0 .and. key < KEY_ESCAPE) then
            if (iachar(text(1:1)) >= 32) mods = iand(mods, not(MOD_ALT))
        end if

        if (is_modifier_key(key)) then
            call event%accept()
            return
        end if
        associate (scr => st%session%screen)
            bytes = key_bytes(key, iand(mods, not(MOD_META)), text, scr%app_cursor, scr%app_keypad, scr%newline_mode)
        end associate
        if (len(bytes) == 0) return
        call send(st, bytes)
        if (st%view_offset /= 0) then
            st%view_offset = 0
            call update_bar(st)
        end if
        st%blink_on = .true.
        call st%blink_timer%start(BLINK_MS)
        call st%w%update()
        call event%accept()
    end subroutine key_press

    !> Focus slot: show the cursor as a block, and tell the program if it asked (mode 1004).
    subroutine on_focus_in(reason, data)
        integer, intent(in) :: reason   !! why the focus changed (unused)
        class(*), intent(inout), optional :: data   !! the terminal's state (a term_state)
        select type (data)
        type is (term_state)
            data%focused = .true.
            data%blink_on = .true.
            call data%blink_timer%start(BLINK_MS)
            if (data%session%screen%focus_events) call send(data, achar(27)//'[I')
            call data%w%update()
        end select
    end subroutine on_focus_in

    !> Focus slot: show the cursor as an outline, and tell the program if it asked (mode 1004).
    subroutine on_focus_out(reason, data)
        integer, intent(in) :: reason   !! why the focus changed (unused)
        class(*), intent(inout), optional :: data   !! the terminal's state (a term_state)
        select type (data)
        type is (term_state)
            data%focused = .false.
            call data%blink_timer%stop()
            if (data%session%screen%focus_events) call send(data, achar(27)//'[O')
            call data%w%update()
        end select
    end subroutine on_focus_out

    !> Timer slot: blink the cursor.
    subroutine on_blink(data)
        class(*), intent(inout), optional :: data   !! the terminal's state (a term_state)
        select type (data)
        type is (term_state)
            data%blink_on = .not. data%blink_on
            call data%w%update()
        end select
    end subroutine on_blink

    ! ==================================================================
    ! clipboard

    !> Put the selected text on the clipboard (`mode`: QClipboard_Clipboard or, on X11, QClipboard_Selection).
    subroutine set_clipboard(st, mode)
        type(term_state), intent(in) :: st   !! the terminal's state
        integer, intent(in) :: mode   !! QClipboard_Clipboard or QClipboard_Selection
        type(QClipboard) :: cb
        cb = QGuiApplication_clipboard()
        call cb%setText(selection_text(st), mode)
    end subroutine set_clipboard

    !> Send the clipboard's text to the program (bracketed if it asked), and show the bottom of the output.
    subroutine paste_from(st, mode)
        type(term_state), intent(inout) :: st   !! the terminal's state
        integer, intent(in) :: mode   !! QClipboard_Clipboard or QClipboard_Selection
        type(QClipboard) :: cb
        character(len=:), allocatable :: text
        cb = QGuiApplication_clipboard()
        text = cb%text(mode)
        if (len(text) == 0) return
        call send(st, paste_bytes(text, st%session%screen%bracketed_paste))
        st%view_offset = 0
        call update_bar(st)
        if (st%alive) call st%w%update()
    end subroutine paste_from

    !> The selected text: lines joined by LF, except where a line wrapped.
    function selection_text(st) result(s)
        type(term_state), intent(in) :: st   !! the terminal's state
        character(len=:), allocatable :: s
        type(cell_t), allocatable :: cells(:)
        integer(int64) :: l1, l2, id
        integer :: c1, c2, a, b
        logical :: ok, wrapped
        s = ''
        if (.not. st%has_sel) return
        call sel_range(st, l1, c1, l2, c2)
        allocate(cells(st%session%screen%cols))
        do id = l1, l2
            call st%session%screen%line_by_id(id, cells, ok, wrapped)
            if (.not. ok) cycle
            a = 1
            b = size(cells)
            if (id == l1) a = c1
            if (id == l2) b = c2
            s = s // st%session%screen%line_text(cells, a, b)
            if (id < l2 .and. .not. (wrapped .and. b == size(cells))) s = s // achar(10)
        end do
    end function selection_text

    ! ==================================================================
    ! mouse

    !> The (line id, column) under a widget position, and the screen row.
    subroutine hit(st, x, y, id, col, row)
        type(term_state), intent(in) :: st   !! the terminal's state
        real(c_double), intent(in) :: x, y   !! a position in the widget, in pixels
        integer(int64), intent(out) :: id   !! the id of the line there
        integer, intent(out) :: col, row   !! the column and screen row there
        associate (scr => st%session%screen)
            col = min(max(int((x - PAD) / st%cell_w) + 1, 1), scr%cols)
            row = min(max(int((y - PAD) / st%cell_h) + 1, 1), scr%rows)
            id = scr%view_top_id(st%view_offset) + row - 1
        end associate
    end subroutine hit

    !> True if mouse events go to the program (it asked, and Shift is not held).
    logical function reporting(st, qmods)
        type(term_state), intent(in) :: st   !! the terminal's state
        integer, intent(in) :: qmods   !! Qt keyboard modifiers
        reporting = st%session%screen%mouse_mode /= MOUSE_OFF .and. iand(qmods, Qt_ShiftModifier) == 0
    end function reporting

    !> Send a mouse event to the program: `button` 0..2 (left, middle, right),
    !> 3 for a release in the old encoding, 64/65 for the wheel; `motion` adds 32.
    subroutine report_mouse(st, button, row, col, qmods, release, motion)
        type(term_state), intent(inout) :: st   !! the terminal's state
        integer, intent(in) :: button, row, col, qmods   !! the button code, the cell, and Qt keyboard modifiers
        logical, intent(in) :: release, motion   !! a release, a motion
        integer :: b
        character(len=16) :: buf
        b = button
        if (iand(qmods, Qt_ShiftModifier) /= 0) b = b + 4
        if (iand(qmods, Qt_AltModifier) /= 0) b = b + 8
        if (iand(qmods, Qt_ControlModifier) /= 0) b = b + 16
        if (motion) b = b + 32
        if (st%session%screen%mouse_sgr) then
            write(buf, '(I0,";",I0,";",I0)') b, col, row
            call send(st, achar(27)//'[<'//trim(buf)//merge('m', 'M', release))
        else
            if (release) b = 3 + (b - button)
            if (col > 223 .or. row > 223) return
            call send(st, achar(27)//'[M'//achar(32 + b)//achar(32 + col)//achar(32 + row))
        end if
    end subroutine report_mouse

    !> The mouse-report button number of a Qt button (0 left, 1 middle, 2 right; -1 other).
    integer function button_code(qbutton)
        integer, intent(in) :: qbutton   !! a Qt mouse button
        select case (qbutton)
        case (Qt_LeftButton)
            button_code = 0
        case (Qt_MiddleButton)
            button_code = 1
        case (Qt_RightButton)
            button_code = 2
        case default
            button_code = -1
        end select
    end function button_code

    !> Milliseconds from an arbitrary start (the system clock).
    integer(int64) function now_ms()
        integer(int64) :: count, rate
        call system_clock(count, rate)
        now_ms = count * 1000_int64 / max(rate, 1_int64)
    end function now_ms

    !> Mouse slot: report the press to the program, or start a selection (or paste, with the middle button on Linux).
    subroutine on_mouse_press(event, data)
        type(QMouseEvent), intent(in) :: event   !! the mouse event
        class(*), intent(inout), optional :: data   !! the terminal's state (a term_state)
        integer(int64) :: id
        integer :: col, row, b
        select type (data)
        type is (term_state)
            call hit(data, event%x(), event%y(), id, col, row)
            if (reporting(data, event%modifiers())) then
                b = button_code(event%button())
                if (b >= 0) then
                    call report_mouse(data, b, row, col, event%modifiers(), .false., .false.)
                    data%mouse_down = b
                    data%last_mouse_row = row
                    data%last_mouse_col = col
                end if
                call event%accept()
                return
            end if
            select case (event%button())
            case (Qt_LeftButton)
                data%has_sel = .false.
                data%selecting = .true.
                data%sel_unit = SEL_CHAR
                if (now_ms() - data%last_dblclick < MULTI_CLICK_MS) then
                    data%sel_unit = SEL_LINE            ! a triple click
                    data%has_sel = .true.
                end if
                data%anchor_line = id
                data%anchor_col = col
                data%cur_line = id
                data%cur_col = col
                call data%w%update()
            case (Qt_MiddleButton)
                if (platform() == PLATFORM_UNIX) call paste_from(data, QClipboard_Selection)
            end select
            call event%accept()
        end select
    end subroutine on_mouse_press

    !> Mouse slot: a double click selects a word.
    subroutine on_mouse_double(event, data)
        type(QMouseEvent), intent(in) :: event   !! the mouse event
        class(*), intent(inout), optional :: data   !! the terminal's state (a term_state)
        integer(int64) :: id
        integer :: col, row
        select type (data)
        type is (term_state)
            if (reporting(data, event%modifiers())) return
            if (event%button() /= Qt_LeftButton) return
            call hit(data, event%x(), event%y(), id, col, row)
            data%sel_unit = SEL_WORD
            data%has_sel = .true.
            data%selecting = .true.
            data%anchor_line = id
            data%anchor_col = col
            data%cur_line = id
            data%cur_col = col
            data%last_dblclick = now_ms()
            call data%w%update()
            call event%accept()
        end select
    end subroutine on_mouse_double

    !> Mouse slot: report the motion to the program, or extend the selection (scrolling at the edges).
    subroutine on_mouse_move(event, data)
        type(QMouseEvent), intent(in) :: event   !! the mouse event
        class(*), intent(inout), optional :: data   !! the terminal's state (a term_state)
        integer(int64) :: id
        integer :: col, row, b
        select type (data)
        type is (term_state)
            call hit(data, event%x(), event%y(), id, col, row)
            if (reporting(data, event%modifiers()) .and. .not. data%selecting) then
                associate (mode => data%session%screen%mouse_mode)
                    if (row == data%last_mouse_row .and. col == data%last_mouse_col) return
                    if (data%mouse_down >= 0 .and. (mode == MOUSE_DRAG .or. mode == MOUSE_ANY)) then
                        call report_mouse(data, data%mouse_down, row, col, event%modifiers(), .false., .true.)
                    else if (data%mouse_down < 0 .and. mode == MOUSE_ANY) then
                        b = 3                            ! no button
                        call report_mouse(data, b, row, col, event%modifiers(), .false., .true.)
                    end if
                    data%last_mouse_row = row
                    data%last_mouse_col = col
                end associate
                return
            end if
            if (.not. data%selecting) return
            ! drag beyond the top or bottom: scroll
            if (event%y() < 0) call scroll_view(data, 1)
            if (event%y() > data%w%height()) call scroll_view(data, -1)
            call hit(data, event%x(), event%y(), id, col, row)
            if (id /= data%anchor_line .or. col /= data%anchor_col .or. data%sel_unit /= SEL_CHAR) then
                data%has_sel = .true.
            end if
            data%cur_line = id
            data%cur_col = col
            call data%w%update()
        end select
    end subroutine on_mouse_move

    !> Mouse slot: report the release, or finish the selection (and, on X11, put it in the selection clipboard).
    subroutine on_mouse_release(event, data)
        type(QMouseEvent), intent(in) :: event   !! the mouse event
        class(*), intent(inout), optional :: data   !! the terminal's state (a term_state)
        integer(int64) :: id
        integer :: col, row
        select type (data)
        type is (term_state)
            if (data%mouse_down >= 0 .and. .not. data%selecting) then
                call hit(data, event%x(), event%y(), id, col, row)
                call report_mouse(data, data%mouse_down, row, col, event%modifiers(), .true., .false.)
                data%mouse_down = -1
                return
            end if
            if (data%selecting .and. event%button() == Qt_LeftButton) then
                data%selecting = .false.
                ! X11: a selection is also put in the selection clipboard
                if (data%has_sel .and. platform() == PLATFORM_UNIX) call set_clipboard(data, QClipboard_Selection)
            end if
        end select
    end subroutine on_mouse_release

    !> Scroll the view by n lines (positive: back into the scrollback).
    subroutine scroll_view(st, n)
        type(term_state), intent(inout) :: st   !! the terminal's state
        integer, intent(in) :: n   !! lines (positive: back into the scrollback)
        integer :: v
        v = min(max(st%view_offset + n, 0), st%session%screen%sb_count)
        if (st%session%screen%alt) v = 0
        if (v /= st%view_offset) then
            st%view_offset = v
            call update_bar(st)
            call st%w%update()
        end if
    end subroutine scroll_view

    !> The lines to scroll for one wheel event (positive: back, up).
    !>
    !> A trackpad reports pixels (`pixel_dy`): one line per `cell_h` pixels,
    !> so scrolling follows the fingers a line at a time. A mouse wheel
    !> reports angles (`angle_dy`, 120 per notch): WHEEL_LINES_PER_NOTCH lines
    !> per notch, and high-resolution wheels scroll part of that. What is
    !> left over is kept in `rest_px` and `rest_angle`; turning back drops it,
    !> so a change of direction takes effect at once.
    pure subroutine wheel_lines(rest_px, rest_angle, pixel_dy, angle_dy, cell_h, lines)
        integer, intent(inout) :: rest_px, rest_angle   !! pixels and angle (x3) not yet scrolled
        integer, intent(in) :: pixel_dy, angle_dy, cell_h   !! the event's pixel and angle deltas, and a line's height
        integer, intent(out) :: lines   !! lines to scroll (positive: back, up)
        integer :: a
        lines = 0
        if (pixel_dy /= 0) then
            rest_angle = 0
            if (rest_px * pixel_dy < 0) rest_px = 0
            rest_px = rest_px + pixel_dy
            lines = rest_px / max(1, cell_h)
            rest_px = rest_px - lines * max(1, cell_h)
        else if (angle_dy /= 0) then
            rest_px = 0
            a = angle_dy * WHEEL_LINES_PER_NOTCH
            if (rest_angle * a < 0) rest_angle = 0
            rest_angle = rest_angle + a
            lines = rest_angle / 120
            rest_angle = rest_angle - lines * 120
        end if
    end subroutine wheel_lines

    !> Wheel slot: scroll the view, or send the program wheel reports or arrow keys, one step at a time.
    subroutine on_wheel(event, data)
        type(QWheelEvent), intent(in) :: event   !! the wheel event
        class(*), intent(inout), optional :: data   !! the terminal's state (a term_state)
        integer(int64) :: id
        integer :: lines, i, col, row
        type(QPoint) :: pd
        character(len=:), allocatable :: arrow
        select type (data)
        type is (term_state)
            pd = event%pixelDelta()
            call wheel_lines(data%wheel_px, data%wheel_angle, pd%y, event%angleDeltaY(), data%cell_h, lines)
            call event%accept()
            if (lines == 0) return
            if (reporting(data, event%modifiers()) .or. data%session%screen%alt) then
                ! Scrolling a program: one step at a time, each after the program
                ! has answered the previous one (with output) or WHEEL_ANSWER_MS
                ! have passed; steps meanwhile are dropped. A program redraws for
                ! each step, and a burst of steps can overfill a relay between
                ! fterm and the program -- `pixi shell` deadlocks when the input
                ! it forwards fills while the program is busy writing.
                if (data%wheel_waiting .and. now_ms() - data%wheel_sent < WHEEL_ANSWER_MS) return
                data%wheel_waiting = .true.
                data%wheel_sent = now_ms()
                if (reporting(data, event%modifiers())) then
                    ! one wheel report per event, as xterm sends
                    call hit(data, event%x(), event%y(), id, col, row)
                    call report_mouse(data, merge(64, 65, lines > 0), row, col, event%modifiers(), .false., .false.)
                else
                    ! full-screen programs (less, vim) scroll with the arrow keys
                    arrow = key_bytes(merge(KEY_UP, KEY_DOWN, lines > 0), 0, '', data%session%screen%app_cursor)
                    do i = 1, min(abs(lines), 3)
                        call send(data, arrow)
                    end do
                end if
            else
                call scroll_view(data, lines)
            end if
        end select
    end subroutine on_wheel

end module fterm_widget
