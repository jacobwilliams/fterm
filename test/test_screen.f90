!> The screen: byte strings -> grid contents, cursor, modes. Every case is
!> also fed in two parts split at every byte position, and must give the
!> same cells, cursor and modes.
program test_screen

    use iso_fortran_env, only: int32, int64
    use fterm_screen
    use fterm_utf8, only: utf8_encode
    use fterm_testing
    implicit none

    character(len=*), parameter :: ESC = achar(27), CSI = achar(27)//'[', CRLF = achar(13)//achar(10)
    type(screen_t) :: s
    type(cell_t), allocatable :: cells(:)
    character(len=:), allocatable :: wide, smile
    logical :: ok
    integer :: i
    type(mark_t), allocatable :: marks(:)

    ! ---- text, wrapping, controls
    call expect(5, 10, 'hello', 'hello', 1, 6, 'plain text')
    call expect(5, 10, 'ab'//CRLF//'cd', 'ab'//achar(10)//'cd', 2, 3, 'CR LF')
    call expect(3, 5, 'abcdefg', 'abcde'//achar(10)//'fg', 2, 3, 'auto-wrap')
    call expect(3, 5, 'abcde', 'abcde', 1, 5, 'pending wrap: cursor stays in the last column')
    call expect(3, 5, 'abcde'//achar(13)//'X', 'Xbcde', 1, 2, 'CR clears the pending wrap')
    call expect(3, 5, CSI//'?7l'//'abcdefg', 'abcdg', 1, 5, 'no auto-wrap: the last column is overwritten')
    call expect(3, 10, 'abc'//achar(8)//achar(8)//'X', 'aXc', 1, 3, 'backspace')
    call expect(3, 20, 'a'//achar(9)//'b'//achar(9)//'c', 'a       b       c', 1, 18, 'tabs')
    call expect(3, 20, CSI//'3g'//ESC//'[5G'//ESC//'H'//achar(13)//achar(9)//'x', '    x', 1, 6, 'HTS and TBC')
    call expect(3, 10, 'abc'//achar(10)//'d', 'abc'//achar(10)//'   d', 2, 5, 'LF keeps the column')
    call expect(3, 10, CSI//'20h'//'abc'//achar(10)//'d', 'abc'//achar(10)//'d', 2, 2, 'LNM: LF is CR LF')
    call expect(3, 10, 'a'//achar(7)//'b', 'ab', 1, 3, 'BEL is not printed')

    ! ---- cursor movement
    call expect(5, 10, CSI//'3;4HX', achar(10)//achar(10)//'   X', 3, 5, 'CUP')
    call expect(5, 10, CSI//'HX', 'X', 1, 2, 'CUP home')
    call expect(5, 10, CSI//'99;99HX', achar(10)//achar(10)//achar(10)//achar(10)//'         X', 5, 10, &
                'CUP clamped')
    call expect(5, 10, CSI//'3;3H'//CSI//'AX', achar(10)//'  X', 2, 4, 'CUU')
    call expect(5, 10, CSI//'B'//CSI//'2CX', achar(10)//'  X', 2, 4, 'CUD, CUF')
    call expect(5, 10, 'abcd'//CSI//'3DX', 'aXcd', 1, 3, 'CUB')
    call expect(5, 10, 'ab'//CSI//'2EX', 'ab'//achar(10)//achar(10)//'X', 3, 2, 'CNL')
    call expect(5, 10, CSI//'3;5H'//CSI//'FX', achar(10)//'X', 2, 2, 'CPL')
    call expect(5, 10, 'abc'//CSI//'6GX', 'abc  X', 1, 7, 'CHA')
    call expect(5, 10, CSI//'4dX', achar(10)//achar(10)//achar(10)//'X', 4, 2, 'VPA')
    call expect(5, 10, ESC//'7'//CSI//'3;3H'//ESC//'8X', 'X', 1, 2, 'DECSC / DECRC')
    call expect(5, 10, CSI//'2;2H'//CSI//'s'//CSI//'H'//CSI//'uX', achar(10)//' X', 2, 3, 'SCOSC / SCORC')

    ! ---- erasing and editing
    call expect(3, 10, 'abcdef'//CSI//'3G'//CSI//'K', 'ab', 1, 3, 'EL 0')
    call expect(3, 10, 'abcdef'//CSI//'3G'//CSI//'1K', '   def', 1, 3, 'EL 1')
    call expect(3, 10, 'abcdef'//CSI//'2K', '', 1, 7, 'EL 2')
    call expect(3, 10, 'aaa'//CRLF//'bbb'//CRLF//'ccc'//CSI//'2;2H'//CSI//'J', 'aaa'//achar(10)//'b', 2, 2, 'ED 0')
    call expect(3, 10, 'aaa'//CRLF//'bbb'//CRLF//'ccc'//CSI//'2;2H'//CSI//'1J', &
                achar(10)//'  b'//achar(10)//'ccc', 2, 2, 'ED 1')
    call expect(3, 10, 'aaa'//CRLF//'bbb'//CSI//'2J', '', 2, 4, 'ED 2')
    call expect(3, 10, 'abcdef'//CSI//'3G'//CSI//'2@', 'ab  cdef', 1, 3, 'ICH')
    call expect(3, 10, 'abcdef'//CSI//'3G'//CSI//'2P', 'abef', 1, 3, 'DCH')
    call expect(3, 10, 'abcdef'//CSI//'3G'//CSI//'2X', 'ab  ef', 1, 3, 'ECH')
    call expect(3, 10, 'abcdef'//CSI//'3G'//CSI//'4h'//'XY', 'abXYcdef', 1, 5, 'insert mode')
    call expect(4, 10, '1'//CRLF//'2'//CRLF//'3'//CSI//'2;1H'//CSI//'L', '1'//achar(10)//achar(10)//'2'// &
                achar(10)//'3', 2, 1, 'IL')
    call expect(4, 10, '1'//CRLF//'2'//CRLF//'3'//CSI//'1;1H'//CSI//'M', '2'//achar(10)//'3', 1, 1, 'DL')
    call expect(3, 10, 'ab'//CSI//'3b', 'abbbb', 1, 6, 'REP')
    call expect(2, 3, ESC//'#8', 'EEE'//achar(10)//'EEE', 1, 1, 'DECALN')

    ! ---- scrolling
    call expect(3, 10, '1'//CRLF//'2'//CRLF//'3'//CRLF//'4', '2'//achar(10)//'3'//achar(10)//'4', 3, 2, &
                'scroll at the bottom')
    call expect(4, 10, '1'//CRLF//'2'//CRLF//'3'//CRLF//'4'//CSI//'2;3r'//CSI//'3;1H'//achar(10)//'x', &
                '1'//achar(10)//'3'//achar(10)//'x'//achar(10)//'4', 3, 2, 'scroll region')
    call expect(3, 10, '1'//CRLF//'2'//CRLF//'3'//CSI//'H'//ESC//'M', achar(10)//'1'//achar(10)//'2', 1, 1, &
                'RI at the top')
    call expect(3, 10, '1'//CRLF//'2'//CRLF//'3'//CSI//'S', '2'//achar(10)//'3', 3, 2, 'SU')
    call expect(3, 10, '1'//CRLF//'2'//CRLF//'3'//CSI//'T', achar(10)//'1'//achar(10)//'2', 3, 2, 'SD')
    call expect(4, 10, CSI//'2;3r'//CSI//'?6h'//'x'//CSI//'5;1Hy', achar(10)//'x'//achar(10)//'y', 3, 2, &
                'origin mode')

    ! ---- wide and combining characters
    wide = utf8_encode(int(z'4E2D', int32))
    smile = utf8_encode(int(z'1F600', int32))
    call expect(3, 10, wide//'a', wide//'a', 1, 4, 'wide character: two cells')
    call expect(3, 5, 'abcd'//wide, 'abcd'//achar(10)//wide, 2, 3, 'wide character wraps early')
    call expect(3, 10, 'e'//utf8_encode(int(z'0301', int32))//'x', 'e'//utf8_encode(int(z'0301', int32))//'x', &
                1, 3, 'combining mark joins the cell before')
    call expect(3, 10, wide//wide//CSI//'2GX', ' X'//wide, 1, 3, 'overwriting half of a wide character')
    call expect(3, 10, smile, smile, 1, 3, 'emoji')

    ! ---- character sets
    call expect(3, 10, ESC//'(0'//'lqk'//ESC//'(B'//'q', utf8_encode(int(z'250C', int32))// &
                utf8_encode(int(z'2500', int32))//utf8_encode(int(z'2510', int32))//'q', 1, 5, 'DEC line drawing')
    call expect(3, 10, ESC//')0'//achar(14)//'x'//achar(15)//'x', utf8_encode(int(z'2502', int32))//'x', 1, 3, &
                'SO / SI')

    ! ---- attributes and colors
    call s%init(3, 20)
    call s%feed(CSI//'1;4;31;42mA'//CSI//'0mB'//CSI//'38;5;196;48;2;1;2;3mC'//CSI//'38:2::10:20:30mD'// &
                CSI//'7;9;95mE'//CSI//'22;27;29;39;49mF')
    associate (c => s%lines(1)%cells)
        call check(iand(c(1)%attr, ATTR_BOLD) /= 0 .and. iand(c(1)%attr, ATTR_UNDERLINE) /= 0, 'SGR bold, underline')
        call check(c(1)%fg == 1 .and. c(1)%bg == 2, 'SGR 31 / 42')
        call check(c(2)%attr == 0 .and. c(2)%fg == COLOR_DEFAULT .and. c(2)%bg == COLOR_DEFAULT, 'SGR 0')
        call check(c(3)%fg == 196, 'SGR 38;5;n')
        call check(c(3)%bg == COLOR_RGB + 1 * 65536 + 2 * 256 + 3, 'SGR 48;2;r;g;b')
        call check(c(4)%fg == COLOR_RGB + 10 * 65536 + 20 * 256 + 30, 'SGR 38:2::r:g:b')
        call check(iand(c(5)%attr, ATTR_INVERSE) /= 0 .and. iand(c(5)%attr, ATTR_STRIKE) /= 0 .and. c(5)%fg == 13, &
                   'SGR 7, 9, 95')
        call check(c(6)%attr == 0 .and. c(6)%fg == COLOR_DEFAULT .and. c(6)%bg == COLOR_DEFAULT, 'SGR resets')
    end associate
    call s%init(3, 10)
    call s%feed(CSI//'44m'//CSI//'2J')
    call check(s%lines(2)%cells(5)%bg == 4, 'erase uses the background color')
    call s%init(3, 10)
    call s%feed(CSI//'4:0mx'//CSI//'4:3my')
    call check(iand(s%lines(1)%cells(1)%attr, ATTR_UNDERLINE) == 0, 'SGR 4:0: no underline')
    call check(iand(s%lines(1)%cells(2)%attr, ATTR_UNDERLINE) /= 0, 'SGR 4:3: underline')

    ! ---- modes
    call s%init(3, 10)
    call s%feed(CSI//'?1h'//CSI//'?2004h'//CSI//'?25l'//ESC//'='//CSI//'?1002h'//CSI//'?1006h'//CSI//'5 q')
    call check(s%app_cursor .and. s%bracketed_paste .and. .not. s%cursor_visible .and. s%app_keypad, 'DECSET modes')
    call check(s%mouse_mode == MOUSE_DRAG .and. s%mouse_sgr .and. s%cursor_shape == 5, 'mouse modes, DECSCUSR')
    call s%feed(CSI//'?1l'//CSI//'?2004l'//CSI//'?25h'//ESC//'>'//CSI//'?1002l')
    call check(.not. (s%app_cursor .or. s%bracketed_paste .or. s%app_keypad) .and. s%cursor_visible .and. &
               s%mouse_mode == MOUSE_OFF, 'DECRST modes')
    call s%feed(CSI//'?7l'//CSI//'4h'//CSI//'!p')
    call check(s%autowrap .and. .not. s%insert, 'DECSTR')

    ! ---- alternate screen
    call s%init(3, 10)
    call s%feed('main'//CSI//'?1049h'//'alt')
    call check(s%alt .and. s%row_text(1) == '    alt', 'switch to the alternate screen (cleared, cursor kept)')
    call s%feed(CSI//'?1049l')
    call check(.not. s%alt .and. s%row_text(1) == 'main' .and. s%col == 5, 'back to the main screen, cursor restored')
    call s%feed(CSI//'?47h'//'x'//CSI//'?47l'//CSI//'?47h')
    call check(index(s%row_text(1), 'x') == 5, 'mode 47 keeps the alternate screen')

    ! ---- scrollback
    call s%init(3, 10, scrollback=5)
    do i = 1, 10
        call s%feed(achar(48 + mod(i, 10))//CRLF)
    end do
    call check(s%history_count() == 5, 'scrollback limit')
    allocate(cells(10))
    call s%line_by_id(s%first_line_id(), cells, ok)
    call check(ok .and. s%line_text(cells) == '4', 'oldest kept line')
    call s%line_by_id(s%view_top_id(1), cells, ok)
    call check(ok .and. s%line_text(cells) == '8', 'view scrolled back one line')
    call check(s%view_top_id(0) == s%first_line_id() + 5, 'view at the bottom')
    call s%feed(CSI//'3J')
    call check(s%history_count() == 0, 'ED 3 clears the scrollback')
    call s%init(3, 10, scrollback=5)
    call s%feed(CSI//'?1049h'//'1'//CRLF//'2'//CRLF//'3'//CRLF//'4')
    call check(s%history_count() == 0, 'no scrollback from the alternate screen')
    call s%set_scrollback_limit(2)
    call s%init(3, 10, scrollback=5)
    call s%feed('1'//CRLF//'2'//CRLF//'3'//CRLF//'4'//CRLF//'5')
    call s%set_scrollback_limit(1)
    call check(s%history_count() == 1, 'smaller scrollback limit')
    call s%line_by_id(s%first_line_id(), cells, ok)
    call check(ok .and. s%line_text(cells) == '2', 'smaller limit keeps the newest lines')

    ! ---- replies
    call s%init(5, 10)
    call s%feed(CSI//'3;4H'//CSI//'6n'//CSI//'5n'//CSI//'c'//CSI//'>c'//CSI//'18t')
    call check_str(s%take_response(), CSI//'3;4R'//CSI//'0n'//CSI//'?62;22c'//CSI//'>1;10;0c'//CSI//'8;5;10t', &
                   'DSR, DA1, DA2, size report')
    call check_str(s%take_response(), '', 'response taken')

    ! ---- title
    call s%init(3, 10)
    call s%feed(ESC//']0;my title'//achar(7))
    call check(s%title == 'my title' .and. s%title_changed, 'OSC 0 title')
    call s%feed(ESC//']2;other'//ESC//'\')
    call check(s%title == 'other', 'OSC 2 title with ST')
    call s%feed(ESC//']8;;http://x'//ESC//'\link'//ESC//']8;;'//ESC//'\')
    call check(s%row_text(1) == 'link', 'OSC 8 ignored')

    ! ---- resize
    call s%init(5, 10, scrollback=100)
    call s%feed('1'//CRLF//'2'//CRLF//'3'//CRLF//'4'//CRLF//'5')
    call s%resize(3, 4)
    call check(s%rows == 3 .and. s%cols == 4 .and. s%row_text(1) == '3' .and. s%row == 3, &
               'shrink: the cursor line stays visible')
    call check(s%history_count() == 2, 'shrink: lines go to the scrollback')
    call s%resize(6, 12)
    call check(s%rows == 6 .and. s%cols == 12 .and. s%row_text(1) == '1' .and. s%row_text(5) == '5', &
               'grow: lines come back from the scrollback')
    call check(s%history_count() == 0 .and. s%row == 5 .and. s%col == 2, 'grow: cursor on the same character')
    call s%feed(CSI//'6;12HZ')
    call check(s%lines(6)%cells(12)%ch == iachar('Z'), 'new size used')

    ! ---- reflow
    call s%init(5, 10, scrollback=100)
    call s%feed('abcdefghijklmno'//CRLF//'$ ')     ! wraps after j; the prompt below
    call check(s%row_text(2) == 'klmno' .and. s%lines(1)%wrapped, 'wrapped line')
    call s%resize(5, 20)
    call check(s%row_text(1) == 'abcdefghijklmno' .and. s%row_text(2) == '$', 'wider: the line is joined')
    call check(s%row == 2 .and. s%col == 3, 'wider: the cursor follows')
    call s%resize(5, 5)
    call check(s%row_text(1) == 'abcde' .and. s%row_text(2) == 'fghij' .and. s%row_text(3) == 'klmno' .and. &
               s%row_text(4) == '$', 'narrower: wrapped again')
    call check(s%row == 4 .and. s%col == 3, 'narrower: the cursor follows')
    call s%resize(3, 5)                            ! 4 lines on 3 rows: 1 to the scrollback
    call check(s%history_count() == 1 .and. s%row_text(1) == 'fghij' .and. s%row_text(3) == '$', &
               'fewer rows: the top goes to the scrollback')
    call s%resize(4, 30)
    call check(s%history_count() == 0 .and. s%row_text(1) == 'abcdefghijklmno' .and. s%row_text(2) == '$', &
               'wide again: all back on one line')

    ! the cursor's line keeps its rows, as shells expect when they redraw it
    call s%init(3, 10, scrollback=100)
    call s%feed('$ abcdefghijk')                   ! a prompt and a command on two rows
    call s%resize(3, 20)
    call check(s%row_text(1) == '$ abcdefgh' .and. s%row_text(2) == 'ijk' .and. s%row == 2 .and. s%col == 4, &
               'the cursor line is not reflowed')
    call s%feed(achar(13)//CSI//'A'//CSI//'J'//'$ abcdefghijk')   ! zsh: up the rows it drew, redraw
    call check(s%row_text(1) == '$ abcdefghijk' .and. s%row_text(2) == '' .and. s%row == 1, &
               'so the shell redraws it once')
    call s%resize(3, 8)
    call check(s%row_text(1) == '$ abcdef' .and. s%row == 1 .and. s%col == 8, 'narrower: cut, the cursor clamped')
    call s%feed(achar(13)//CSI//'J'//'$ abcdefghijk')            ! zsh: it drew one row: no up
    call check(s%row_text(1) == '$ abcdef' .and. s%row_text(2) == 'ghijk' .and. s%row == 2, &
               'and the redraw wraps it without a copy')

    call s%init(3, 10, scrollback=100)
    call s%feed('$ ls'//CRLF//'a  b'//CRLF//'$ ')
    call s%resize(3, 6)
    call check(s%row_text(1) == '$ ls' .and. s%row_text(2) == 'a  b' .and. s%row_text(3) == '$' .and. &
               s%row == 3 .and. s%col == 3, 'short lines are not joined; the cursor after a blank stays')
    call s%resize(2, 6)
    call s%resize(3, 6)
    call check(s%row_text(1) == '$ ls' .and. s%history_count() == 0, 'shrink then grow: nothing lost')

    call s%init(3, 5, scrollback=100)
    call s%feed('abc'//wide//'d'//CRLF)            ! the wide character fits: abc + 2 cells
    call s%resize(3, 4)
    call check(s%row_text(1) == 'abc' .and. index(s%row_text(2), wide) == 1, 'a wide character is not split')
    call s%resize(3, 5)
    call check(s%row_text(1) == 'abc'//wide .and. s%row_text(2) == 'd', 'and joined again without the gap')

    ! zsh ends a prompt that fills the row exactly with CR LF: that row is
    ! counted with the cursor's line, so it keeps its row too
    call s%init(4, 6, scrollback=100)
    call s%feed('out'//CRLF//'$ abc '//CRLF//CSI//'K')
    call s%resize(4, 4)
    call check(s%row_text(1) == 'out' .and. s%row_text(2) == '$ ab' .and. s%row == 3, &
               'a full row above the cursor is not reflowed')
    call s%feed(achar(13)//CSI//'A'//CSI//'J'//'$ abc ')        ! zsh: up the one row it drew
    call check(s%row_text(2) == '$ ab' .and. s%row_text(3) == 'c' .and. index(s%text(), '$ ab'//achar(10)//'$') == 0, &
               'so the redraw leaves no copy')

    ! a shell redrawing its prompt from the wrong line (a resize race)
    ! erases the end of a wrapped line: it must not be joined to the prompt
    call s%init(3, 10, scrollback=100)
    call s%feed('0123456789abc'//CRLF//'$ ')       ! a wrapped line, then the prompt
    call s%feed(CSI//'A'//achar(13)//CSI//'J'//'$ ')  ! up one too many, erase, redraw
    call check(.not. s%lines(1)%wrapped, 'erasing from column 1 ends the wrap of the line before')
    call s%resize(3, 20)
    call check(s%row_text(1) == '0123456789' .and. s%row_text(2) == '$', 'so reflow does not join it to the prompt')

    call s%init(3, 10, scrollback=100)
    call s%feed('main'//CRLF//CSI//'?1049h'//'alt')
    call s%resize(3, 2)
    call s%feed(CSI//'?1049l')
    call check(s%row_text(1) == 'ma' .and. s%row_text(2) == 'in' .and. s%row == 3 .and. s%col == 1, &
               'the main screen reflows behind the alternate screen')

    ! marks (a selection's ends) move with their characters
    call s%init(5, 10, scrollback=100)
    call s%feed('abcdefghijklmno'//CRLF//'xyz'//CRLF//'$ ')
    marks = [mark_t(s%first_line_id() + 1, 2), mark_t(s%first_line_id() + 2, 3), mark_t(s%first_line_id() + 2, 8)]
    call check(mark_char(marks(1)) == 'l' .and. mark_char(marks(2)) == 'z', 'marks: before')
    call s%resize(5, 20, marks)
    call check(mark_char(marks(1)) == 'l' .and. marks(1)%col == 12 .and. mark_char(marks(2)) == 'z', &
               'marks: wider, joined')
    call check(marks(3)%line == marks(2)%line .and. marks(3)%col == 8, 'marks: past the text, as far past it')
    call s%resize(2, 4, marks)                     ! 'l' goes to the scrollback
    call check(mark_char(marks(1)) == 'l' .and. marks(1)%col == 4 .and. mark_char(marks(2)) == 'z' .and. &
               marks(1)%line <= s%first_line_id() + s%history_count() - 1, 'marks: narrower, into the scrollback')
    call s%resize(5, 10, marks)
    call check(mark_char(marks(1)) == 'l' .and. marks(1)%col == 2 .and. mark_char(marks(2)) == 'z' .and. &
               marks(1)%line == s%first_line_id() + 1, 'marks: back where they were')
    call s%resize(2, 10)                           ! abcdefghij, klmno to the scrollback
    call s%feed(CSI//'?1049h'//'alt')
    marks = [mark_t(s%last_line_id() - 1, 2), mark_t(s%first_line_id(), 3)]   ! the l on the alternate screen; the c
    call s%resize(2, 30, marks)
    call check(marks(1)%line == s%last_line_id() - 1 .and. marks(1)%col == 2, 'marks: the alternate screen is not reflowed')
    call check(mark_char(marks(2)) == 'c' .and. marks(2)%col == 3, 'marks: the scrollback behind it is')

    ! ---- RIS
    call s%init(3, 10)
    call s%feed(CSI//'?1h'//CSI//'31mabc'//ESC//'c')
    call check(s%text() == '' .and. .not. s%app_cursor .and. s%fg == COLOR_DEFAULT .and. s%row == 1, 'RIS')

    ! ---- clear_all
    call s%init(3, 10, scrollback=10)
    call s%feed('1'//CRLF//'2'//CRLF//'3'//CRLF//'4'//CRLF//'$ ')
    call s%clear_all()
    call check(s%history_count() == 0 .and. s%row_text(1) == '$' .and. s%row == 1 .and. s%col == 3, &
               'clear keeps the cursor line')

    ! ---- dirty lines
    call s%init(3, 10)
    call s%clear_dirty()
    call s%feed(CSI//'2;1Hx')
    call check(s%dirty(2) .and. .not. s%dirty(3), 'dirty lines')

    call finish('test_screen')

contains

    !> The character at a mark.
    function mark_char(m) result(ch)
        type(mark_t), intent(in) :: m   !! the mark
        character(len=1) :: ch
        type(cell_t) :: line(s%cols)
        logical :: found
        call s%line_by_id(m%line, line, found)
        ch = '?'
        if (found) ch = achar(line(m%col)%ch)
    end function mark_char

    !> Feed `bytes` to a rows x cols screen: check its text and the cursor,
    !> then check that feeding it split at every byte gives the same screen.
    subroutine expect(rows, cols, bytes, text, row, col, what)
        integer, intent(in) :: rows, cols, row, col
        character(len=*), intent(in) :: bytes, text, what
        type(screen_t) :: a, b
        integer :: k
        logical :: same
        call a%init(rows, cols)
        call a%feed(bytes)
        call check_str(a%text(), text, what)
        if (a%row /= row .or. a%col /= col) then
            call check(.false., what//': cursor')
            write(*, '(A,I0,A,I0,A,I0,A,I0)') '      cursor ', a%row, ',', a%col, '  expected ', row, ',', col
        end if
        same = .true.
        do k = 1, len(bytes) - 1
            call b%init(rows, cols)
            call b%feed(bytes(1:k))
            call b%feed(bytes(k + 1:))
            if (.not. same_screen(a, b)) then
                same = .false.
                write(*, '(A,I0)') '      differs when split after byte ', k
                exit
            end if
        end do
        call check(same, what//': split at every byte')
    end subroutine expect

    logical function same_screen(a, b)
        type(screen_t), intent(in) :: a, b
        integer :: r
        same_screen = a%row == b%row .and. a%col == b%col .and. (a%wrap_pending .eqv. b%wrap_pending) .and. &
                      a%fg == b%fg .and. a%bg == b%bg .and. a%attr == b%attr .and. (a%alt .eqv. b%alt) .and. &
                      a%top == b%top .and. a%bottom == b%bottom .and. a%sb_count == b%sb_count .and. &
                      (a%insert .eqv. b%insert) .and. (a%autowrap .eqv. b%autowrap)
        if (.not. same_screen) return
        do r = 1, a%rows
            same_screen = all(a%lines(r)%cells%ch == b%lines(r)%cells%ch) .and. &
                          all(a%lines(r)%cells%attr == b%lines(r)%cells%attr) .and. &
                          all(a%lines(r)%cells%fg == b%lines(r)%cells%fg) .and. &
                          all(a%lines(r)%cells%bg == b%lines(r)%cells%bg) .and. &
                          all(a%lines(r)%cells%mark1 == b%lines(r)%cells%mark1)
            if (.not. same_screen) return
        end do
    end function same_screen

end program test_screen
