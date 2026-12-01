!> QtfTerminal, headless (QT_QPA_PLATFORM=offscreen): size after a resize,
!> painted colors and the cursor, the title signal, keys (including Tab)
!> reaching a program, and the finished signal.
module test_widget_slots

    implicit none

    type :: log_t
        character(len=:), allocatable :: title
        integer :: finished = -999
        integer :: bells = 0
    end type log_t

contains

    !> `s` without its blanks and line breaks.
    function no_space(s) result(t)
        character(len=*), intent(in) :: s   !! the text
        character(len=:), allocatable :: t
        integer :: k
        t = ''
        do k = 1, len(s)
            if (index(' '//achar(10)//achar(13), s(k:k)) == 0) t = t//s(k:k)
        end do
    end function no_space

    subroutine on_title(title, data)
        character(len=*), intent(in) :: title
        class(*), intent(inout), optional :: data
        select type (data)
        type is (log_t)
            data%title = title
        end select
    end subroutine on_title

    subroutine on_finished(code, data)
        integer, intent(in) :: code
        class(*), intent(inout), optional :: data
        select type (data)
        type is (log_t)
            data%finished = code
        end select
    end subroutine on_finished

    subroutine on_bell(data)
        class(*), intent(inout), optional :: data
        select type (data)
        type is (log_t)
            data%bells = data%bells + 1
        end select
    end subroutine on_bell

end module test_widget_slots

program test_widget

    use qt
    use fterm
    use fterm_testing
    use test_widget_slots
    implicit none

    character(len=*), parameter :: ESC = achar(27), CSI = achar(27)//'['
    type(QApplication) :: app
    type(QWidget) :: win
    type(QLineEdit) :: other
    type(QVBoxLayout) :: layout
    type(QtfTerminal) :: term
    type(log_t), target :: log
    type(QColor) :: c
    type(QKeyEvent) :: ev
    integer :: cw, ch, stat, bw, i, rp, ra, n, total
    type(QWheelEvent) :: wev
    type(QScrollBar) :: bar
    type(QSize) :: hint
    logical :: ok
    character(len=:), allocatable :: selected

    app = QApplication()
    win = QWidget()
    layout = QVBoxLayout(win)
    term = QtfTerminal(win)
    other = QLineEdit(parent=win)        ! something else to take the focus
    call layout%addWidget(term)
    call layout%addWidget(other)
    call term%titleChanged%connect(on_title, log)
    call term%finished%connect(on_finished, log)
    call term%bell%connect(on_bell, log)

    cw = term%cellWidth()
    ch = term%cellHeight()
    call check(cw > 0 .and. ch > 0, 'cell size from the font')
    bar = term%scrollBar()
    hint = bar%sizeHint()
    bw = hint%width
    call check(bw > 0, 'a scroll bar')

    ! ---- size
    call term%setMinimumSize(40 * cw + 4 + bw, 10 * ch + 4)
    call term%setMaximumSize(40 * cw + 4 + bw, 10 * ch + 4)
    call win%show()
    call settle()
    call check_int(term%cols(), 40, 'columns from the widget width')
    call check_int(term%rows(), 10, 'rows from the widget height')

    ! ---- painting
    call term%feed(CSI//'41m  '//CSI//'0m'//CSI//'5;1H'//CSI//'38;2;0;255;0m'//repeat('#', 10)//CSI//'0m')
    call settle()
    c = pixel(1, 1)
    call check(c%r == 205 .and. c%g == 49 .and. c%b == 49, 'red background (SGR 41)')
    c = pixel(1, 8)
    call check(c%r == 30 .and. c%g == 30 .and. c%b == 30, 'default background')
    call check(any_pixel_green(5, 3), 'green text (SGR 38;2)')

    ! ---- painted rows are cached: changes must still show
    call term%feed(ESC//'7'//CSI//'1;1H'//CSI//'42m  '//CSI//'0m'//ESC//'8')   ! red -> green, same row
    call settle()
    c = pixel(1, 1)
    call check(c%g == 188 .and. c%r == 13, 'a changed row is painted again')
    call term%setColors(background=QColor(0, 0, 80))
    call settle()
    c = pixel(1, 8)
    call check(c%r == 0 .and. c%g == 0 .and. c%b == 80, 'new colors repaint the cached rows')
    call term%setColors(background=QColor(30, 30, 30))
    call term%selectAll()
    call settle()
    c = pixel(3, 8)
    call check(c%r == 38 .and. c%g == 79 .and. c%b == 120, 'a selection repaints the cached rows')

    ! ---- the cursor: a block when focused
    call term%setFocus()
    call settle()
    if (term%hasFocus()) then
        c = pixel(5, 11)
        call check(c%r == 212 .and. c%g == 212 .and. c%b == 212, 'block cursor')
    else
        print '(A)', 'note: the offscreen platform did not give the focus; cursor check skipped'
    end if

    ! ---- signals from output
    call term%feed(ESC//']0;fterm test'//achar(7)//achar(7))
    call check(allocated(log%title), 'titleChanged emitted')
    if (allocated(log%title)) call check_str(log%title, 'fterm test', 'title text')
    call check_int(log%bells, 1, 'bell emitted')

    ! ---- resize
    call term%feed(CSI//'2J'//CSI//'H'//'first line'//achar(13)//achar(10)//repeat('w', 35)//'X'//achar(13)//achar(10))
    call term%selectAll()
    selected = no_space(term%selectedText())
    call term%setMinimumSize(30 * cw + 4 + bw, 6 * ch + 4)
    call term%setMaximumSize(30 * cw + 4 + bw, 6 * ch + 4)
    call settle()
    call check(term%cols() == 30 .and. term%rows() == 6, 'resized')
    call check(index(selected, 'X') > 0 .and. no_space(term%selectedText()) == selected, &
               'the selection is kept, with its text, across a reflowing resize')

    ! ---- the scroll bar follows the scrollback
    call term%clear()
    do i = 1, 20                         ! 20 lines and the cursor's on 6 rows: 15 in the scrollback
        call term%feed('line'//achar(13)//achar(10))
    end do
    call check(bar%maximum() == 15 .and. bar%value() == 15, 'scroll bar range: the scrollback, at the bottom')
    call bar%setValue(5)                 ! the user drags it up
    call settle()
    c = pixel(1, 20)
    call check(c%r == 30, 'scrolled back (still painted)')
    call term%feed('more'//achar(13)//achar(10))
    call check(bar%value() == 5, 'the view stays on the same lines while output arrives')
    call term%scrollToBottom()
    call check(bar%value() == bar%maximum(), 'scrollToBottom moves the bar')
    ! a mouse wheel notch: 3 lines back; and down again
    wev = QWheelEvent(10.0d0, 10.0d0, 0, 120)
    ok = QCoreApplication_sendEvent(term, wev)
    call wev%delete()
    call check(bar%value() == bar%maximum() - 3, 'wheel notch scrolls 3 lines')
    wev = QWheelEvent(10.0d0, 10.0d0, 0, -120)
    ok = QCoreApplication_sendEvent(term, wev)
    call wev%delete()
    call check(bar%value() == bar%maximum(), 'wheel notch back down')
    call term%feed(CSI//'?1049h')
    call check(bar%maximum() == 0, 'no scrollback range on the alternate screen')
    call term%feed(CSI//'?1049l')
    call check(bar%maximum() == 16, 'range back on the main screen')

    ! ---- wheel and trackpad steps
    rp = 0
    ra = 0
    total = 0
    do i = 1, 10                         ! a trackpad: 10 events of 4 px, 16 px lines
        call wheel_lines(rp, ra, 4, 0, 16, n)
        call check(n == 0 .or. n == 1, 'trackpad: at most one line per small event')
        total = total + n
    end do
    call check(total == 2 .and. rp == 8, 'trackpad: one line per line height of movement')
    call wheel_lines(rp, ra, -4, 0, 16, n)
    call check(n == 0 .and. rp == -4, 'trackpad: turning back drops the rest')
    call wheel_lines(rp, ra, 40, 0, 16, n)
    call check(n == 2 .and. rp == 8, 'trackpad: a fast swipe scrolls several lines')
    rp = 0
    ra = 0
    call wheel_lines(rp, ra, 0, 120, 16, n)
    call check(n == 3, 'wheel: 3 lines per notch')
    call wheel_lines(rp, ra, 0, 40, 16, n)
    call check(n == 1 .and. ra == 0, 'high-resolution wheel: a line per third of a notch')
    call wheel_lines(rp, ra, 0, -120, 16, n)
    call check(n == -3, 'wheel down')

    ! ---- keys reach a program (cat, echoed by the terminal), Tab included
    call term%feed(CSI//'2J'//CSI//'H')
    call term%start('cat', stat=stat)
    call check(stat == 0 .and. term%isRunning(), 'cat started')
    call settle()
    call term%setFocus()
    call key(Qt_Key_X, 0, 'x')
    call key(Qt_Key_Tab, 0, achar(9))
    call key(Qt_Key_Y, 0, 'y')
    ok = wait_for('x       y')
    call check(ok, 'keys and Tab reach the program')
    if (.not. ok) print '(A)', '      screen: "'//visible(term%screenText())//'"'
    call check(.not. other%hasFocus(), 'Tab did not move the focus')

    ! ---- selection and copy
    call term%selectAll()
    call check(index(term%selectedText(), 'x') > 0, 'select all')

    ! ---- finished
    call term%sendText(achar(13)//achar(4))   ! Enter, then Ctrl+D: end of input for cat
    ok = wait_finished()
    call check(ok .and. log%finished == 0, 'finished emitted with exit code 0')
    call check(.not. term%isRunning(), 'not running')

    call win%delete()
    call finish('test_widget')

contains

    subroutine settle()
        integer :: i
        do i = 1, 20
            call QApplication_processEvents()
        end do
    end subroutine settle

    !> The color in the middle of a cell.
    type(QColor) function pixel(row, col)
        integer, intent(in) :: row, col
        type(QPixmap) :: pm
        type(QImage) :: img
        real :: dpr
        pm = term%grab()
        img = pm%toImage()
        dpr = real(img%width()) / real(term%width())
        pixel = img%pixelColor(nint(dpr * (2 + (col - 1) * cw + cw / 2)), nint(dpr * (2 + (row - 1) * ch + ch / 2)))
        call img%delete()
    end function pixel

    !> True if some pixel of the cells (row, 1..ncols) is green.
    logical function any_pixel_green(row, ncols)
        integer, intent(in) :: row, ncols
        type(QPixmap) :: pm
        type(QImage) :: img
        type(QColor) :: k
        integer :: x, y
        real :: dpr
        pm = term%grab()
        img = pm%toImage()
        dpr = real(img%width()) / real(term%width())
        any_pixel_green = .false.
        do y = nint(dpr * (2 + (row - 1) * ch)), nint(dpr * (2 + row * ch)) - 1
            do x = nint(dpr * 2), nint(dpr * (2 + ncols * cw)) - 1
                k = img%pixelColor(x, y)
                if (k%g > 150 .and. k%r < 100 .and. k%b < 100) then
                    any_pixel_green = .true.
                    exit
                end if
            end do
            if (any_pixel_green) exit
        end do
        call img%delete()
    end function any_pixel_green

    !> A key press sent to the terminal widget.
    subroutine key(code, mods, text)
        integer, intent(in) :: code, mods
        character(len=*), intent(in) :: text
        logical :: r
        ev = QKeyEvent(QEvent_KeyPress, code, mods, text)
        r = QCoreApplication_sendEvent(term, ev)
        call ev%delete()
    end subroutine key

    real function now()
        integer :: count, rate
        call system_clock(count, rate)
        now = real(count) / real(rate)
    end function now

    logical function wait_for(text)
        character(len=*), intent(in) :: text
        real :: t0
        t0 = now()
        wait_for = .false.
        do while (now() - t0 < 10.0)
            call QApplication_processEvents()
            call term%processOutput()
            if (index(term%screenText(), text) > 0) then
                wait_for = .true.
                return
            end if
        end do
    end function wait_for

    logical function wait_finished()
        real :: t0
        t0 = now()
        wait_finished = .false.
        do while (now() - t0 < 10.0)
            call QApplication_processEvents()
            if (log%finished /= -999) then
                wait_finished = .true.
                return
            end if
        end do
    end function wait_finished

end program test_widget
