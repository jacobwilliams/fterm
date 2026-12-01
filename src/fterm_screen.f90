!> The terminal screen: a grid of character cells and everything the escape
!> sequences change -- the cursor, the pen (colors and attributes), modes,
!> the scroll region, tab stops, the alternate screen and the scrollback.
!>
!> `screen_t` extends the parser's `vt_handler`, so `feed` turns a
!> program's output straight into screen contents. Replies the program waits
!> for (cursor position, device attributes) collect in `response`; whoever
!> owns the pseudo-terminal sends them back (`take_response`).
!>
!> Cells hold only integers (see PLAN.md: gfortran and allocatable character
!> components in structure constructors). Rows and columns are 1-based.
module fterm_screen

    use iso_fortran_env, only: int32, int64
    use fterm_utf8, only: char_width, utf8_encode
    use fterm_vt, only: vt_handler, vt_params, vt_parser
    implicit none
    private

    ! ---- colors: COLOR_DEFAULT, an index 0..255, or COLOR_RGB + r*65536 + g*256 + b
    integer(int32), parameter, public :: COLOR_DEFAULT = -1
    integer(int32), parameter, public :: COLOR_RGB = int(z'01000000', int32)

    ! ---- attribute bits
    integer(int32), parameter, public :: ATTR_BOLD = 1, ATTR_FAINT = 2, ATTR_ITALIC = 4, &
        ATTR_UNDERLINE = 8, ATTR_BLINK = 16, ATTR_INVERSE = 32, ATTR_INVISIBLE = 64, &
        ATTR_STRIKE = 128, ATTR_WIDE = 256, ATTR_WIDE_CONT = 512
    !> The attributes the pen sets (not the width bits).
    integer(int32), parameter :: PEN_ATTRS = 255

    ! ---- mouse tracking modes (mouse_mode)
    integer, parameter, public :: MOUSE_OFF = 0, MOUSE_CLICK = 1000, MOUSE_DRAG = 1002, MOUSE_ANY = 1003

    ! ---- character sets
    integer, parameter :: CS_ASCII = 0, CS_DEC_GRAPHICS = 1, CS_UK = 2

    !> One character cell. A wide character takes two cells: the first has
    !> ATTR_WIDE, the second ATTR_WIDE_CONT and code point 0.
    type, public :: cell_t
        integer(int32) :: ch = 32                  !! code point
        integer(int32) :: fg = COLOR_DEFAULT
        integer(int32) :: bg = COLOR_DEFAULT
        integer(int32) :: attr = 0
        integer(int32) :: mark1 = 0                !! combining marks (0: none)
        integer(int32) :: mark2 = 0
    end type cell_t

    !> One line of cells. Scrollback lines are trimmed of trailing blanks.
    type, public :: line_t
        type(cell_t), allocatable :: cells(:)
        logical :: wrapped = .false.               !! continues on the next line (auto-wrap)
        logical :: full = .false.                  !! a character was written in the last column
    end type line_t

    !> A position in the text: a line id and a column. A resize moves marks
    !> passed to it with their characters, as reflow moves the text (see
    !> screen_resize); a selection's ends are kept this way.
    type, public :: mark_t
        integer(int64) :: line = 0                 !! the line's id
        integer :: col = 1                         !! the column
    end type mark_t

    !> What DECSC saves.
    type :: saved_cursor_t
        integer :: row = 1, col = 1
        logical :: wrap_pending = .false.
        integer(int32) :: fg = COLOR_DEFAULT, bg = COLOR_DEFAULT, attr = 0
        logical :: origin = .false.
        integer :: g(0:1) = CS_ASCII
        integer :: gl = 0
    end type saved_cursor_t

    !> The screen.
    type, extends(vt_handler), public :: screen_t
        integer :: rows = 0, cols = 0
        type(line_t), allocatable :: lines(:)      !! the screen being shown
        type(line_t), allocatable :: other(:)      !! the other one (the main screen while `alt`)
        logical :: alt = .false.                   !! the alternate screen is shown

        ! cursor and pen
        integer :: row = 1, col = 1
        logical :: wrap_pending = .false.          !! a character was written in the last column
        integer(int32) :: fg = COLOR_DEFAULT, bg = COLOR_DEFAULT, attr = 0
        type(saved_cursor_t) :: saved(0:1)         !! DECSC, for the main (0) and alternate (1) screens
        integer(int32) :: last_char = 0            !! for REP

        ! scroll region and tabs
        integer :: top = 1, bottom = 0
        logical, allocatable :: tabs(:)

        ! modes
        logical :: autowrap = .true.               !! DECAWM (7)
        logical :: origin = .false.                !! DECOM (6)
        logical :: insert = .false.                !! IRM (4)
        logical :: newline_mode = .false.          !! LNM (20)
        logical :: app_cursor = .false.            !! DECCKM (1)
        logical :: app_keypad = .false.            !! DECKPAM / DECKPNM
        logical :: bracketed_paste = .false.       !! 2004
        logical :: cursor_visible = .true.         !! DECTCEM (25)
        logical :: reverse_video = .false.         !! DECSCNM (5)
        logical :: focus_events = .false.          !! 1004
        logical :: mouse_sgr = .false.             !! 1006
        logical :: sync_output = .false.           !! 2026
        integer :: mouse_mode = MOUSE_OFF          !! 1000, 1002 or 1003
        integer :: cursor_shape = 0                !! DECSCUSR (0..6)

        ! character sets
        integer :: g(0:1) = CS_ASCII
        integer :: gl = 0

        ! scrollback: a ring of lines, oldest first from sb_first
        type(line_t), allocatable :: sb(:)
        integer :: sb_limit = 1000
        integer :: sb_first = 1, sb_count = 0
        integer(int64) :: sb_dropped = 0           !! lines dropped from the ring since the start
        integer(int64) :: sb_pushed = 0            !! lines added to the scrollback since the start

        ! changes, for whoever shows the screen
        logical, allocatable :: dirty(:)           !! rows changed since `clear_dirty`
        character(len=:), allocatable :: title
        logical :: title_changed = .false.
        integer :: bells = 0                       !! BEL count (the owner resets it)
        character(len=:), allocatable :: response  !! bytes to send back to the program

        type(vt_parser) :: parser
    contains
        procedure :: init => screen_init
        procedure :: feed => screen_feed
        procedure :: resize => screen_resize
        procedure :: reset => screen_reset
        procedure :: set_scrollback_limit
        procedure :: clear_scrollback
        procedure :: clear_all
        procedure :: take_response
        procedure :: clear_dirty
        procedure :: any_dirty
        procedure :: mark_all_dirty
        procedure :: cell => screen_cell
        procedure :: row_text
        procedure :: text => screen_text
        procedure :: history_count
        procedure :: line_by_id
        procedure :: first_line_id
        procedure :: last_line_id
        procedure :: view_top_id
        procedure :: line_text
        ! vt_handler
        procedure :: vt_print => screen_print
        procedure :: vt_execute => screen_execute
        procedure :: vt_csi => screen_csi
        procedure :: vt_esc => screen_esc
        procedure :: vt_osc => screen_osc
    end type screen_t

    public :: color_rgb_value, is_blank_cell

contains

    ! ==================================================================
    ! setup

    !> A screen of `rows` x `cols` cells, with `scrollback` lines of history.
    subroutine screen_init(self, rows, cols, scrollback)
        class(screen_t), intent(inout) :: self   !! the screen
        integer, intent(in) :: rows, cols   !! the size
        integer, intent(in), optional :: scrollback   !! lines of scrollback kept (default: unchanged, 1000 at first)
        self%rows = max(1, rows)
        self%cols = max(1, cols)
        if (present(scrollback)) self%sb_limit = max(0, scrollback)
        call new_lines(self%lines, self%rows, self%cols)
        call new_lines(self%other, self%rows, self%cols)
        if (allocated(self%sb)) deallocate(self%sb)
        allocate(self%sb(max(1, self%sb_limit)))
        self%sb_first = 1
        self%sb_count = 0
        self%sb_dropped = 0
        self%sb_pushed = 0
        self%alt = .false.
        if (allocated(self%dirty)) deallocate(self%dirty)
        allocate(self%dirty(self%rows))
        self%dirty = .true.
        self%title = ''
        self%response = ''
        call self%parser%reset()
        call reset_state(self)
    end subroutine screen_init

    !> Allocate `rows` blank lines of `cols` cells.
    subroutine new_lines(lines, rows, cols)
        type(line_t), allocatable, intent(inout) :: lines(:)   !! the lines (reallocated)
        integer, intent(in) :: rows, cols   !! how many, and how long
        integer :: r
        if (allocated(lines)) deallocate(lines)
        allocate(lines(rows))
        do r = 1, rows
            allocate(lines(r)%cells(cols))
        end do
    end subroutine new_lines

    !> Modes, cursor, pen, region and tabs to their power-on values.
    subroutine reset_state(self)
        type(screen_t), intent(inout) :: self   !! the screen
        integer :: c
        self%row = 1
        self%col = 1
        self%wrap_pending = .false.
        self%fg = COLOR_DEFAULT
        self%bg = COLOR_DEFAULT
        self%attr = 0
        self%saved = saved_cursor_t()
        self%top = 1
        self%bottom = self%rows
        self%autowrap = .true.
        self%origin = .false.
        self%insert = .false.
        self%newline_mode = .false.
        self%app_cursor = .false.
        self%app_keypad = .false.
        self%bracketed_paste = .false.
        self%cursor_visible = .true.
        self%reverse_video = .false.
        self%focus_events = .false.
        self%mouse_sgr = .false.
        self%sync_output = .false.
        self%mouse_mode = MOUSE_OFF
        self%cursor_shape = 0
        self%g = CS_ASCII
        self%gl = 0
        self%last_char = 0
        if (allocated(self%tabs)) deallocate(self%tabs)
        allocate(self%tabs(self%cols))
        self%tabs = [(mod(c - 1, 8) == 0 .and. c > 1, c = 1, self%cols)]
    end subroutine reset_state

    !> RIS: back to the initial state (the scrollback is kept).
    subroutine screen_reset(self)
        class(screen_t), intent(inout) :: self   !! the screen
        integer :: r
        if (self%alt) call swap_screens(self)
        call reset_state(self)
        do r = 1, self%rows
            call blank_line(self, self%lines(r))
        end do
        self%title = ''
        self%title_changed = .true.
        call self%mark_all_dirty()
    end subroutine screen_reset

    !> Feed a program's output.
    subroutine screen_feed(self, bytes)
        class(screen_t), intent(inout) :: self   !! the screen
        character(len=*), intent(in) :: bytes   !! the program's output
        type(vt_parser) :: p
        ! the parser is part of the screen; work on a copy so that it is not
        ! changed through two names while it calls back into the screen
        p = self%parser
        call p%feed(bytes, self)
        self%parser = p
    end subroutine screen_feed

    !> The bytes to send back to the program, and forget them.
    function take_response(self) result(s)
        class(screen_t), intent(inout) :: self   !! the screen
        character(len=:), allocatable :: s
        s = self%response
        self%response = ''
    end function take_response

    !> Mark every row as unchanged (after showing them).
    subroutine clear_dirty(self)
        class(screen_t), intent(inout) :: self   !! the screen
        self%dirty = .false.
    end subroutine clear_dirty

    !> True if any row changed since `clear_dirty`.
    logical function any_dirty(self)
        class(screen_t), intent(in) :: self   !! the screen
        any_dirty = any(self%dirty)
    end function any_dirty

    !> Mark every row as changed.
    subroutine mark_all_dirty(self)
        class(screen_t), intent(inout) :: self   !! the screen
        self%dirty = .true.
    end subroutine mark_all_dirty

    ! ==================================================================
    ! size

    !> Change the size. The main screen and the scrollback are reflowed:
    !> lines that auto-wrapped are joined and wrapped again at the new width,
    !> and the screen is filled from the bottom, so lines that went to the
    !> scrollback when it shrank come back when it grows.
    !>
    !> The cursor's line is not reflowed: its rows are cut or padded and the
    !> cursor keeps its row. Shells (zsh, bash's readline) redraw the line
    !> they edit on SIGWINCH assuming it kept its rows -- they move up by the
    !> rows they drew it on -- so a reflowed prompt would be drawn twice.
    !>
    !> The alternate screen (full-screen programs, which redraw themselves)
    !> is only cut or padded.
    !>
    !> `marks` (line ids and columns) are moved with their characters.
    subroutine screen_resize(self, rows, cols, marks)
        class(screen_t), intent(inout) :: self   !! the screen
        integer, intent(in) :: rows, cols   !! the new size
        type(mark_t), intent(inout), optional :: marks(:)
            !! positions to move with their characters (such as a selection's ends)
        integer :: nr, nc, shift, c, q
        logical, allocatable :: tabs(:), on_alt(:)
        type(line_t), allocatable :: main(:)
        type(mark_t), allocatable :: sb_marks(:)
        integer(int64), allocatable :: alt_row(:)
        nr = max(1, rows)
        nc = max(1, cols)
        if (nr == self%rows .and. nc == self%cols) return
        if (self%alt) then
            ! marks on the screen are on the alternate screen, which is not
            ! reflowed; those in the scrollback are reflowed with it
            if (present(marks)) then
                alt_row = marks%line - (self%sb_dropped + self%sb_count)
                on_alt = alt_row > 0
                sb_marks = pack(marks, .not. on_alt)
            else
                allocate(sb_marks(0), on_alt(0), alt_row(0))
            end if
            ! the main screen is in `other`, its cursor saved by mode 1049
            call move_alloc(self%other, main)
            call reflow(self, main, nr, nc, self%saved(0)%row, self%saved(0)%col, self%saved(0)%wrap_pending, sb_marks)
            call move_alloc(main, self%other)
            shift = max(0, self%row - nr)
            call resize_lines(self, self%lines, nr, nc, shift, .false.)
            self%row = self%row - shift
            self%wrap_pending = .false.
            if (present(marks)) then
                marks = unpack(sb_marks, .not. on_alt, marks)
                do q = 1, size(marks)
                    if (.not. on_alt(q)) cycle
                    marks(q)%line = self%sb_dropped + self%sb_count + max(1_int64, min(alt_row(q) - shift, int(nr, int64)))
                    marks(q)%col = max(1, min(marks(q)%col, nc))
                end do
            end if
        else
            call move_alloc(self%lines, main)
            call reflow(self, main, nr, nc, self%row, self%col, self%wrap_pending, marks)
            call move_alloc(main, self%lines)
            call resize_lines(self, self%other, nr, nc, 0, .false.)
        end if
        self%rows = nr
        allocate(tabs(nc))
        tabs = [(mod(c - 1, 8) == 0 .and. c > 1, c = 1, nc)]
        tabs(1:min(nc, self%cols)) = self%tabs(1:min(nc, self%cols))
        call move_alloc(tabs, self%tabs)
        self%cols = nc
        self%top = 1
        self%bottom = nr
        self%row = min(max(self%row, 1), nr)
        self%col = min(max(self%col, 1), nc)
        self%saved%row = min(self%saved%row, nr)
        self%saved%col = min(self%saved%col, nc)
        deallocate(self%dirty)
        allocate(self%dirty(nr))
        self%dirty = .true.
    end subroutine screen_resize

    !> Reflow the scrollback and the main screen `lines` to nr x nc, moving
    !> the cursor (row, col, pending) and the marks with their characters.
    subroutine reflow(self, lines, nr, nc, row, col, pending, marks)
        type(screen_t), intent(inout) :: self   !! the screen
        type(line_t), allocatable, intent(inout) :: lines(:)   !! the main screen's lines (replaced by nr new ones)
        integer, intent(in) :: nr, nc   !! the new size
        integer, intent(inout) :: row, col   !! the cursor, moved with its character
        logical, intent(inout) :: pending   !! the cursor's pending wrap
        type(mark_t), intent(inout), optional :: marks(:)   !! positions moved with their characters
        type(line_t), allocatable :: logical_lines(:), out(:)
        type(cell_t), allocatable :: buf(:)
        integer, allocatable :: kind(:)          !! 0: reflowed; 1, 2: a row of the cursor's line kept as it is (2: wrapped)
        integer :: nlog, nout, last, r, i, k, n, cur_log, cur_cell, top, out_row, out_col, cl_start, cl_end
        logical :: cur_pending, placed, prev_wrapped
        ! the marks: their old line (1 = the oldest scrollback line), the logical
        ! line and cell they fall in (0: none; < 0: that many lines below the
        ! text), and their output line and column
        integer, allocatable :: m_idx(:), m_log(:), m_cell(:), m_out(:), m_col(:)
        integer :: nm, q
        integer(int64) :: base

        nm = 0
        if (present(marks)) nm = size(marks)
        allocate(m_idx(nm), m_log(nm), m_cell(nm), m_out(nm), m_col(nm))
        do q = 1, nm
            m_idx(q) = int(max(0_int64, min(marks(q)%line - self%sb_dropped, int(huge(1), int64))))
        end do
        m_log = 0
        m_cell = 0
        m_out = 0
        m_col = 1

        ! ---- 1. the logical lines: scrollback, then the screen down to the
        ! cursor or the last row with text, whichever is lower
        last = min(row, size(lines))
        do r = size(lines), row + 1, -1
            if (.not. all(is_blank_cell(lines(r)%cells)) .or. lines(r)%wrapped) then
                last = r
                exit
            end if
        end do
        ! the rows of the cursor's line
        cl_start = row
        do while (cl_start > 1)
            if (.not. lines(cl_start - 1)%wrapped) exit
            cl_start = cl_start - 1
        end do
        ! a row filled to the last column just above it, ended by CR LF, is
        ! one the shell also counts: zsh ends a prompt that fills the row
        ! exactly with CR LF (rather than leave the cursor in the last column)
        if (cl_start > 1) then
            if (lines(cl_start - 1)%full) cl_start = cl_start - 1
            do while (cl_start > 1)
                if (.not. lines(cl_start - 1)%wrapped) exit
                cl_start = cl_start - 1
            end do
        end if
        cl_end = row
        do while (cl_end < last)
            if (.not. lines(cl_end)%wrapped) exit
            cl_end = cl_end + 1
        end do
        allocate(logical_lines(self%sb_count + last + 1), kind(self%sb_count + last + 1))
        kind = 0
        allocate(buf(0))
        nlog = 0
        cur_log = 0
        cur_cell = 0
        prev_wrapped = .false.
        do i = 1, self%sb_count + last
            if (i <= self%sb_count) then
                k = sb_slot(self, i)
                call append(self%sb(k), .false., i)
            else
                r = i - self%sb_count
                if (r >= cl_start .and. r <= cl_end) then
                    if (size(buf) > 0) call close_line()   ! what came before ends here
                    prev_wrapped = .false.
                    call add_kept(lines(r), r == row, i)
                else
                    call append(lines(r), .false., i)
                end if
            end if
        end do
        if (size(buf) > 0 .or. nlog == 0) call close_line()
        where (m_idx > self%sb_count + last) m_log = -(m_idx - (self%sb_count + last))

        ! ---- 2. wrap them again at nc columns
        allocate(out(max(16, nlog + 16)))
        nout = 0
        out_row = 0
        out_col = 1
        cur_pending = .false.
        do i = 1, nlog
            call split(i)
        end do
        if (out_row == 0) then              ! (no cursor line: keep it at the bottom)
            out_row = nout
            out_col = 1
        end if

        ! ---- 3. the last nr lines are the screen (keeping the cursor's line
        ! on it), the ones before go to the scrollback
        top = max(1, nout - nr + 1)
        if (out_row < top) top = out_row
        call clear_scrollback_keep_ids(self)
        base = self%sb_dropped                  ! output line i becomes line id base + i
        do q = 1, nm
            if (m_log(q) > 0) then
                marks(q)%line = base + m_out(q)
                marks(q)%col = m_col(q)
            else if (m_log(q) < 0) then         ! a blank row below the text
                marks(q)%line = base + min(nout - m_log(q), top - 1 + nr)
                marks(q)%col = max(1, min(marks(q)%col, nc))
            end if
        end do
        do i = 1, top - 1
            call push_line(self, out(i))
        end do
        if (allocated(lines)) deallocate(lines)
        allocate(lines(nr))
        do r = 1, nr
            allocate(lines(r)%cells(nc))
            lines(r)%cells = cell_t()
            lines(r)%wrapped = .false.
            i = top + r - 1
            if (i <= nout) then
                n = min(nc, size(out(i)%cells))
                lines(r)%cells(1:n) = out(i)%cells(1:n)
                lines(r)%wrapped = out(i)%wrapped
                lines(r)%full = out(i)%full
            end if
        end do
        row = out_row - top + 1
        col = out_col
        pending = cur_pending

    contains

        !> Add a physical line to the logical line being built.
        subroutine append(line, has_cursor, idx)
            type(line_t), intent(in) :: line   !! a physical line
            logical, intent(in) :: has_cursor   !! the cursor is on it
            integer, intent(in) :: idx   !! its old line (1 = the oldest scrollback line)
            integer :: m, q
            m = 0
            if (allocated(line%cells)) m = size(line%cells)
            ! a wide character that did not fit left a blank at the end of the
            ! line before: that blank is not part of the text
            if (prev_wrapped .and. m > 0 .and. size(buf) > 0) then
                if (iand(line%cells(1)%attr, ATTR_WIDE) /= 0 .and. is_blank_cell(buf(size(buf)))) &
                    buf = buf(1:size(buf) - 1)
            end if
            if (has_cursor) then
                cur_log = nlog + 1
                cur_cell = size(buf) + col
            end if
            do q = 1, nm
                if (m_idx(q) /= idx) cycle
                m_log(q) = nlog + 1
                m_cell(q) = size(buf) + marks(q)%col
            end do
            if (m > 0) buf = [buf, line%cells(1:m)]
            prev_wrapped = line%wrapped
            if (.not. line%wrapped) call close_line()
        end subroutine append

        !> A row of the cursor's line, kept as it is.
        subroutine add_kept(line, has_cursor, idx)
            type(line_t), intent(in) :: line   !! a row of the cursor's line
            logical, intent(in) :: has_cursor   !! the cursor is on it
            integer, intent(in) :: idx   !! its old line (1 = the oldest scrollback line)
            integer :: q
            nlog = nlog + 1
            if (nlog > size(logical_lines)) call grow(logical_lines, nlog)
            if (nlog > size(kind)) kind = [kind, [(0, k = 1, size(logical_lines) - size(kind))]]
            logical_lines(nlog)%cells = line%cells
            logical_lines(nlog)%full = line%full
            kind(nlog) = merge(2, 1, line%wrapped)
            if (has_cursor) then
                cur_log = nlog
                cur_cell = col
            end if
            do q = 1, nm
                if (m_idx(q) /= idx) cycle
                m_log(q) = nlog
                m_cell(q) = marks(q)%col
            end do
        end subroutine add_kept

        !> The logical line in buf is complete: trim its trailing blanks.
        subroutine close_line()
            integer :: m
            m = size(buf)
            do while (m > 0)
                if (.not. is_blank_cell(buf(m))) exit
                m = m - 1
            end do
            nlog = nlog + 1
            if (nlog > size(logical_lines)) call grow(logical_lines, nlog)
            if (nlog > size(kind)) kind = [kind, [(0, k = 1, size(logical_lines) - size(kind))]]
            kind(nlog) = 0
            logical_lines(nlog)%cells = buf(1:m)
            logical_lines(nlog)%wrapped = .false.
            logical_lines(nlog)%full = .false.
            deallocate(buf)
            allocate(buf(0))
        end subroutine close_line

        !> Wrap logical line i into lines of nc cells.
        subroutine split(i)
            integer, intent(in) :: i   !! the logical line
            type(cell_t), allocatable :: cells(:)
            integer :: m, j, c, w, target, q
            logical :: has_marks
            cells = logical_lines(i)%cells
            m = size(cells)
            if (kind(i) > 0) then                   ! a row of the cursor's line: cut or padded
                call new_out()
                n = min(nc, m)
                out(nout)%cells(1:n) = cells(1:n)
                if (m > nc) then
                    if (iand(cells(nc)%attr, ATTR_WIDE) /= 0) out(nout)%cells(nc) = cell_t()
                end if
                out(nout)%wrapped = kind(i) == 2
                out(nout)%full = logical_lines(i)%full .and. m <= nc
                do q = 1, nm
                    if (m_log(q) /= i) cycle
                    m_out(q) = nout
                    m_col(q) = max(1, min(m_cell(q), nc))
                end do
                if (i == cur_log) then
                    call place(nout, min(cur_cell, nc))
                    cur_pending = pending .and. cur_cell <= nc
                end if
                return
            end if
            target = 0
            if (i == cur_log) then
                target = cur_cell
                if (m < target - 1) then           ! the cursor is past the text: keep its column
                    cells = [cells, [(cell_t(), j = 1, target - 1 - m)]]
                    m = size(cells)
                end if
            end if
            has_marks = any(m_log == i)
            call new_out()
            c = 0
            placed = .false.
            j = 1
            do while (j <= m)
                w = 1
                if (iand(cells(j)%attr, ATTR_WIDE) /= 0 .and. j < m) then
                    if (iand(cells(j + 1)%attr, ATTR_WIDE_CONT) /= 0) w = 2
                end if
                if (iand(cells(j)%attr, ATTR_WIDE_CONT) /= 0) then
                    j = j + 1                       ! (an orphan half)
                    cycle
                end if
                if (w == 2 .and. nc < 2) then        ! cannot be shown: a blank
                    w = 1
                    cells(j) = cell_t()
                end if
                if (c + w > nc) then
                    out(nout)%wrapped = .true.
                    call new_out()
                    c = 0
                end if
                if (target >= j .and. target < j + w) call place(nout, c + 1 + (target - j))
                if (has_marks) then
                    do q = 1, nm
                        if (m_log(q) /= i .or. m_out(q) /= 0) cycle
                        if (m_cell(q) < j .or. m_cell(q) >= j + w) cycle
                        m_out(q) = nout
                        m_col(q) = c + 1 + (m_cell(q) - j)
                    end do
                end if
                out(nout)%cells(c + 1:c + w) = cells(j:j + w - 1)
                c = c + w
                j = j + w
            end do
            if (has_marks) then                     ! marks past the text: as far past it as they were
                do q = 1, nm
                    if (m_log(q) /= i .or. m_out(q) /= 0) cycle
                    m_out(q) = nout
                    m_col(q) = max(1, min(nc, c + m_cell(q) - m))
                end do
            end if
            if (target > m) then                    ! the cursor just after the text
                if (c >= nc) then
                    call place(nout, nc)
                    cur_pending = .true.
                else
                    call place(nout, c + 1)
                end if
            else if (target > 0 .and. pending .and. placed) then
                ! the cursor was on the last character with a wrap pending
                if (out_col >= nc) then
                    cur_pending = .true.
                else
                    out_col = out_col + 1
                end if
            end if
        end subroutine split

        !> Put the cursor at row `r`, column `c` of the output lines.
        subroutine place(r, c)
            integer, intent(in) :: r, c   !! the output line and column
            out_row = r
            out_col = c
            placed = .true.
        end subroutine place

        !> Start a new, blank output line.
        subroutine new_out()
            nout = nout + 1
            if (nout > size(out)) call grow(out, nout)
            allocate(out(nout)%cells(nc))
            out(nout)%cells = cell_t()
            out(nout)%wrapped = .false.
            out(nout)%full = .false.
        end subroutine new_out

        !> Make room for at least `need` lines in `a`, keeping its contents.
        subroutine grow(a, need)
            type(line_t), allocatable, intent(inout) :: a(:)   !! the lines
            integer, intent(in) :: need   !! the size needed
            type(line_t), allocatable :: b(:)
            integer :: q
            allocate(b(max(2 * size(a), need)))
            do q = 1, size(a)
                call move_alloc(a(q)%cells, b(q)%cells)
                b(q)%wrapped = a(q)%wrapped
                b(q)%full = a(q)%full
            end do
            call move_alloc(b, a)
        end subroutine grow

    end subroutine reflow

    !> Empty the scrollback ring for refilling. Line ids move on by the lines
    !> removed, as for clear_scrollback.
    subroutine clear_scrollback_keep_ids(self)
        type(screen_t), intent(inout) :: self   !! the screen
        integer :: i
        do i = 1, size(self%sb)
            if (allocated(self%sb(i)%cells)) deallocate(self%sb(i)%cells)
        end do
        self%sb_dropped = self%sb_dropped + self%sb_count
        self%sb_first = 1
        self%sb_count = 0
    end subroutine clear_scrollback_keep_ids

    !> push_scrollback without counting the line as newly pushed (reflow).
    subroutine push_line(self, line)
        type(screen_t), intent(inout) :: self   !! the screen
        type(line_t), intent(in) :: line   !! the line to add
        call push_scrollback(self, line)
        self%sb_pushed = self%sb_pushed - 1
    end subroutine push_line

    !> Cut or pad `lines` to `nr` x `nc`, dropping the first `shift` lines (to the
    !> scrollback if `save`). For the alternate screen, which is not reflowed.
    subroutine resize_lines(self, lines, nr, nc, shift, save)
        type(screen_t), intent(inout) :: self   !! the screen
        type(line_t), allocatable, intent(inout) :: lines(:)   !! the lines (replaced)
        integer, intent(in) :: nr, nc, shift   !! the new size, and how many lines to drop from the top
        logical, intent(in) :: save          !! lines shifted off the top go to the scrollback
        type(line_t), allocatable :: new(:)
        type(cell_t), allocatable :: cells(:)
        integer :: r, src, n
        allocate(new(nr))
        do r = 1, shift
            if (save) call push_scrollback(self, lines(r))
        end do
        do r = 1, nr
            src = r + shift
            allocate(cells(nc))
            if (src <= size(lines)) then
                n = min(nc, size(lines(src)%cells))
                cells(1:n) = lines(src)%cells(1:n)
                if (n < nc) cells(n + 1:) = cell_t()
                ! a wide character cut in half at the right edge
                if (iand(cells(nc)%attr, ATTR_WIDE) /= 0) cells(nc) = cell_t()
                new(r)%wrapped = lines(src)%wrapped .and. nc >= size(lines(src)%cells)
                new(r)%full = lines(src)%full .and. nc == size(lines(src)%cells)
            end if
            call move_alloc(cells, new(r)%cells)
        end do
        call move_alloc(new, lines)
    end subroutine resize_lines

    ! ==================================================================
    ! scrollback

    !> The number of lines kept in the scrollback (0: none). Older lines are dropped.
    subroutine set_scrollback_limit(self, n)
        class(screen_t), intent(inout) :: self   !! the screen
        integer, intent(in) :: n   !! the number of lines (0: no scrollback)
        type(line_t), allocatable :: sb(:)
        integer :: keep, i, k
        keep = min(self%sb_count, max(0, n))
        allocate(sb(max(1, n)))
        do i = 1, keep
            k = sb_slot(self, self%sb_count - keep + i)
            call move_alloc(self%sb(k)%cells, sb(i)%cells)
            sb(i)%wrapped = self%sb(k)%wrapped
        end do
        self%sb_dropped = self%sb_dropped + (self%sb_count - keep)
        call move_alloc(sb, self%sb)
        self%sb_limit = max(0, n)
        self%sb_first = 1
        self%sb_count = keep
    end subroutine set_scrollback_limit

    !> Forget the scrollback.
    subroutine clear_scrollback(self)
        class(screen_t), intent(inout) :: self   !! the screen
        integer :: i
        do i = 1, size(self%sb)
            if (allocated(self%sb(i)%cells)) deallocate(self%sb(i)%cells)
        end do
        self%sb_dropped = self%sb_dropped + self%sb_count
        self%sb_first = 1
        self%sb_count = 0
    end subroutine clear_scrollback

    !> Clear the scrollback and the screen, keeping the cursor's line, which
    !> moves to the top (what "Clear" does in most terminals).
    subroutine clear_all(self)
        class(screen_t), intent(inout) :: self   !! the screen
        integer :: r
        call self%clear_scrollback()
        if (self%row > 1) then
            call move_alloc(self%lines(self%row)%cells, self%lines(1)%cells)
            allocate(self%lines(self%row)%cells(self%cols))
            self%row = 1
        end if
        do r = 2, self%rows
            call blank_line(self, self%lines(r))
        end do
        call self%mark_all_dirty()
    end subroutine clear_all

    !> The ring index of the i-th oldest scrollback line.
    pure integer function sb_slot(self, i)
        type(screen_t), intent(in) :: self   !! the screen
        integer, intent(in) :: i   !! 1 for the oldest scrollback line
        sb_slot = mod(self%sb_first - 1 + i - 1, size(self%sb)) + 1
    end function sb_slot

    !> Add a copy of `line` (trimmed) to the scrollback.
    subroutine push_scrollback(self, line)
        type(screen_t), intent(inout) :: self   !! the screen
        type(line_t), intent(in) :: line   !! the line to add (a copy is kept)
        integer :: k, n
        if (self%sb_limit <= 0) then
            self%sb_dropped = self%sb_dropped + 1
            self%sb_pushed = self%sb_pushed + 1
            return
        end if
        if (self%sb_count < self%sb_limit) then
            self%sb_count = self%sb_count + 1
            k = sb_slot(self, self%sb_count)
        else
            k = self%sb_first
            self%sb_first = mod(self%sb_first, self%sb_limit) + 1
            self%sb_dropped = self%sb_dropped + 1
        end if
        n = size(line%cells)
        do while (n > 0 .and. .not. line%wrapped)   ! (a wrapped line's blanks are text)
            if (.not. is_blank_cell(line%cells(n))) exit
            n = n - 1
        end do
        self%sb(k)%cells = line%cells(1:n)
        self%sb(k)%wrapped = line%wrapped
        self%sb_pushed = self%sb_pushed + 1
    end subroutine push_scrollback

    !> The number of lines in the scrollback.
    integer function history_count(self)
        class(screen_t), intent(in) :: self   !! the screen
        history_count = self%sb_count
    end function history_count

    ! Lines have ids that stay with their content as it scrolls into the
    ! scrollback: scrollback line i (1 = oldest) is sb_dropped + i, screen
    ! row r is sb_dropped + sb_count + r. Selections use them.

    !> The id of the oldest line kept (the first scrollback line, or the top row).
    integer(int64) function first_line_id(self)
        class(screen_t), intent(in) :: self   !! the screen
        first_line_id = self%sb_dropped + 1
    end function first_line_id

    !> The id of the bottom row of the screen.
    integer(int64) function last_line_id(self)
        class(screen_t), intent(in) :: self   !! the screen
        last_line_id = self%sb_dropped + self%sb_count + self%rows
    end function last_line_id

    !> The id of the top line shown when the view is scrolled back `offset` lines.
    integer(int64) function view_top_id(self, offset)
        class(screen_t), intent(in) :: self   !! the screen
        integer, intent(in) :: offset   !! lines scrolled back (0: the bottom)
        view_top_id = self%sb_dropped + self%sb_count - offset + 1
    end function view_top_id

    !> The cells of the line with id `id`, padded with blanks to `cols`.
    !> `ok` is false (and the cells blank) if there is no such line.
    subroutine line_by_id(self, id, cells, ok, wrapped)
        class(screen_t), intent(in) :: self   !! the screen
        integer(int64), intent(in) :: id   !! the line's id
        type(cell_t), intent(out) :: cells(:)   !! its cells, padded with blanks
        logical, intent(out) :: ok   !! false if there is no such line
        logical, intent(out), optional :: wrapped   !! the line continues on the next one (auto-wrap)
        integer(int64) :: i
        integer :: n, k
        cells = cell_t()
        ok = .false.
        if (present(wrapped)) wrapped = .false.
        i = id - self%sb_dropped
        if (i < 1) return
        if (i <= self%sb_count) then
            k = sb_slot(self, int(i))
            if (allocated(self%sb(k)%cells)) then
                n = min(size(cells), size(self%sb(k)%cells))
                cells(1:n) = self%sb(k)%cells(1:n)
            end if
            if (present(wrapped)) wrapped = self%sb(k)%wrapped
            ok = .true.
        else if (i - self%sb_count <= self%rows) then
            k = int(i - self%sb_count)
            n = min(size(cells), self%cols)
            cells(1:n) = self%lines(k)%cells(1:n)
            if (present(wrapped)) wrapped = self%lines(k)%wrapped
            ok = .true.
        end if
    end subroutine line_by_id

    ! ==================================================================
    ! reading the screen

    !> The cell at (row, col) of the screen.
    type(cell_t) function screen_cell(self, row, col)
        class(screen_t), intent(in) :: self   !! the screen
        integer, intent(in) :: row, col   !! the cell's position
        screen_cell = self%lines(row)%cells(col)
    end function screen_cell

    !> True for a cell that looks like an untouched one.
    elemental logical function is_blank_cell(c)
        type(cell_t), intent(in) :: c   !! the cell
        is_blank_cell = c%ch == 32 .and. c%bg == COLOR_DEFAULT .and. c%attr == 0 .and. c%mark1 == 0
    end function is_blank_cell

    !> The text (UTF-8) of cells c1..c2, without trailing blanks.
    function line_text(self, cells, c1, c2) result(s)
        class(screen_t), intent(in) :: self   !! the screen
        type(cell_t), intent(in) :: cells(:)   !! the cells
        integer, intent(in), optional :: c1, c2   !! the first and last column (default: all)
        character(len=:), allocatable :: s
        integer :: c, a, b
        a = 1
        b = size(cells)
        if (present(c1)) a = max(1, c1)
        if (present(c2)) b = min(size(cells), c2)
        s = ''
        do c = a, b
            if (iand(cells(c)%attr, ATTR_WIDE_CONT) /= 0) cycle
            if (cells(c)%ch == 0) then
                s = s // ' '
                cycle
            end if
            s = s // utf8_encode(cells(c)%ch)
            if (cells(c)%mark1 /= 0) s = s // utf8_encode(cells(c)%mark1)
            if (cells(c)%mark2 /= 0) s = s // utf8_encode(cells(c)%mark2)
        end do
        s = trim(s)
        associate (unused => self%cols)   ! (a type-bound procedure; self is not needed)
        end associate
    end function line_text

    !> The text of a screen row, without trailing blanks.
    function row_text(self, row) result(s)
        class(screen_t), intent(in) :: self   !! the screen
        integer, intent(in) :: row   !! the screen row
        character(len=:), allocatable :: s
        s = self%line_text(self%lines(row)%cells)
    end function row_text

    !> The whole screen as text, rows separated by LF, trailing empty rows dropped.
    function screen_text(self) result(s)
        class(screen_t), intent(in) :: self   !! the screen
        character(len=:), allocatable :: s
        integer :: r, last
        last = 0
        do r = 1, self%rows
            if (len(self%row_text(r)) > 0) last = r
        end do
        s = ''
        do r = 1, last
            s = s // self%row_text(r)
            if (r < last) s = s // achar(10)
        end do
    end function screen_text

    !> The red, green and blue of a COLOR_RGB color.
    pure subroutine color_rgb_value(color, r, g, b)
        integer(int32), intent(in) :: color   !! a COLOR_RGB color
        integer, intent(out) :: r, g, b   !! its red, green and blue, 0..255
        r = iand(ishft(color, -16), 255)
        g = iand(ishft(color, -8), 255)
        b = iand(color, 255)
    end subroutine color_rgb_value

    ! ==================================================================
    ! editing helpers

    !> An erased cell: blank, with the current background color.
    pure type(cell_t) function blank_cell(self)
        type(screen_t), intent(in) :: self   !! the screen
        blank_cell = cell_t(bg=self%bg)
    end function blank_cell

    !> Erase a whole line (with the current background color) and clear its flags.
    subroutine blank_line(self, line)
        type(screen_t), intent(in) :: self   !! the screen
        type(line_t), intent(inout) :: line   !! the line
        if (.not. allocated(line%cells)) allocate(line%cells(self%cols))
        line%cells = blank_cell(self)
        line%wrapped = .false.
        line%full = .false.
    end subroutine blank_line

    !> Before cells c1..c2 of a row change: blank the other halves of wide
    !> characters that the range cuts.
    subroutine split_wide(self, row, c1, c2)
        type(screen_t), intent(inout) :: self   !! the screen
        integer, intent(in) :: row, c1, c2   !! the row and the columns about to change
        associate (cells => self%lines(row)%cells)
            if (c1 > 1 .and. c1 <= self%cols) then
                if (iand(cells(c1)%attr, ATTR_WIDE_CONT) /= 0) cells(c1 - 1) = blank_cell(self)
            end if
            if (c2 < self%cols .and. c2 >= 1) then
                if (iand(cells(c2)%attr, ATTR_WIDE) /= 0) cells(c2 + 1) = blank_cell(self)
            end if
        end associate
    end subroutine split_wide

    !> Erase cells c1..c2 of a row.
    subroutine erase_cells(self, row, c1, c2)
        type(screen_t), intent(inout) :: self   !! the screen
        integer, intent(in) :: row, c1, c2   !! the row and the columns
        integer :: a, b
        a = max(1, c1)
        b = min(self%cols, c2)
        if (a > b) return
        call split_wide(self, row, a, b)
        self%lines(row)%cells(a:b) = blank_cell(self)
        if (b == self%cols) then
            self%lines(row)%wrapped = .false.
            self%lines(row)%full = .false.
        end if
        ! the line before no longer continues here (a shell redrawing its
        ! prompt erases from column 1): reflowing must not join them
        if (a == 1 .and. row > 1) self%lines(row - 1)%wrapped = .false.
        self%dirty(row) = .true.
    end subroutine erase_cells

    !> Scroll rows top..bottom up by n (the top n lines go to the scrollback
    !> if `save`), blank lines entering at the bottom.
    subroutine scroll_up(self, top, bottom, n, save)
        type(screen_t), intent(inout) :: self   !! the screen
        integer, intent(in) :: top, bottom, n   !! the rows that scroll, and by how many lines
        logical, intent(in) :: save   !! lines scrolled off the top go to the scrollback
        type(line_t), allocatable :: tmp(:)
        integer :: k, r
        k = min(n, bottom - top + 1)
        if (k <= 0) return
        allocate(tmp(k))
        do r = 1, k
            if (save) call push_scrollback(self, self%lines(top + r - 1))
            call move_alloc(self%lines(top + r - 1)%cells, tmp(r)%cells)
        end do
        do r = top, bottom - k
            call move_alloc(self%lines(r + k)%cells, self%lines(r)%cells)
            self%lines(r)%wrapped = self%lines(r + k)%wrapped
            self%lines(r)%full = self%lines(r + k)%full
        end do
        do r = 1, k
            call move_alloc(tmp(r)%cells, self%lines(bottom - k + r)%cells)
            call blank_line(self, self%lines(bottom - k + r))
        end do
        self%dirty(top:bottom) = .true.
    end subroutine scroll_up

    !> Scroll rows top..bottom down by n, blank lines entering at the top.
    subroutine scroll_down(self, top, bottom, n)
        type(screen_t), intent(inout) :: self   !! the screen
        integer, intent(in) :: top, bottom, n   !! the rows that scroll, and by how many lines
        type(line_t), allocatable :: tmp(:)
        integer :: k, r
        k = min(n, bottom - top + 1)
        if (k <= 0) return
        allocate(tmp(k))
        do r = 1, k
            call move_alloc(self%lines(bottom - k + r)%cells, tmp(r)%cells)
        end do
        do r = bottom, top + k, -1
            call move_alloc(self%lines(r - k)%cells, self%lines(r)%cells)
            self%lines(r)%wrapped = self%lines(r - k)%wrapped
            self%lines(r)%full = self%lines(r - k)%full
        end do
        do r = 1, k
            call move_alloc(tmp(r)%cells, self%lines(top + r - 1)%cells)
            call blank_line(self, self%lines(top + r - 1))
        end do
        self%dirty(top:bottom) = .true.
    end subroutine scroll_down

    !> Scroll the region up, saving lines when it starts at the top of the main screen.
    subroutine region_up(self, n)
        type(screen_t), intent(inout) :: self   !! the screen
        integer, intent(in) :: n   !! by how many lines
        call scroll_up(self, self%top, self%bottom, n, self%top == 1 .and. .not. self%alt)
    end subroutine region_up

    !> IND / LF: down one line, scrolling at the bottom of the region.
    subroutine index_down(self)
        type(screen_t), intent(inout) :: self   !! the screen
        self%wrap_pending = .false.
        if (self%row == self%bottom) then
            call region_up(self, 1)
        else if (self%row < self%rows) then
            call move_to(self, self%row + 1, self%col)
        end if
    end subroutine index_down

    !> RI: up one line, scrolling at the top of the region.
    subroutine reverse_index(self)
        type(screen_t), intent(inout) :: self   !! the screen
        self%wrap_pending = .false.
        if (self%row == self%top) then
            call scroll_down(self, self%top, self%bottom, 1)
        else if (self%row > 1) then
            call move_to(self, self%row - 1, self%col)
        end if
    end subroutine reverse_index

    !> Move the cursor (absolute screen coordinates, clamped).
    subroutine move_to(self, row, col)
        type(screen_t), intent(inout) :: self   !! the screen
        integer, intent(in) :: row, col   !! the new position (clamped to the screen)
        self%dirty(self%row) = .true.
        self%row = min(max(row, 1), self%rows)
        self%col = min(max(col, 1), self%cols)
        self%wrap_pending = .false.
        self%dirty(self%row) = .true.
    end subroutine move_to

    !> CUP: move to (row, col), relative to the scroll region in origin mode.
    subroutine cursor_position(self, row, col)
        type(screen_t), intent(inout) :: self   !! the screen
        integer, intent(in) :: row, col   !! the new position (1-based; in origin mode, in the region)
        if (self%origin) then
            call move_to(self, min(self%top + row - 1, self%bottom), col)
        else
            call move_to(self, row, col)
        end if
    end subroutine cursor_position

    !> Swap the main and alternate screens.
    subroutine swap_screens(self)
        type(screen_t), intent(inout) :: self   !! the screen
        type(line_t), allocatable :: tmp(:)
        call move_alloc(self%lines, tmp)
        call move_alloc(self%other, self%lines)
        call move_alloc(tmp, self%other)
        self%alt = .not. self%alt
        call self%mark_all_dirty()
    end subroutine swap_screens

    !> DECSC: save the cursor, pen, origin mode and character sets (separately for the main and alternate screens).
    subroutine save_cursor(self)
        type(screen_t), intent(inout) :: self   !! the screen
        integer :: k
        k = merge(1, 0, self%alt)
        self%saved(k) = saved_cursor_t(self%row, self%col, self%wrap_pending, self%fg, self%bg, self%attr, &
                                       self%origin, self%g, self%gl)
    end subroutine save_cursor

    !> DECRC: restore what save_cursor saved.
    subroutine restore_cursor(self)
        type(screen_t), intent(inout) :: self   !! the screen
        integer :: k
        k = merge(1, 0, self%alt)
        associate (s => self%saved(k))
            call move_to(self, s%row, s%col)
            self%wrap_pending = s%wrap_pending
            self%fg = s%fg
            self%bg = s%bg
            self%attr = s%attr
            self%origin = s%origin
            self%g = s%g
            self%gl = s%gl
        end associate
    end subroutine restore_cursor

    !> Switch to (on) or from (off) the alternate screen: modes 47, 1047, 1049.
    subroutine alt_screen(self, on, mode)
        type(screen_t), intent(inout) :: self   !! the screen
        logical, intent(in) :: on   !! to (true) or from (false) the alternate screen
        integer, intent(in) :: mode   !! 47, 1047 or 1049
        integer :: r
        if (on .eqv. self%alt) return
        if (on) then
            if (mode == 1049) call save_cursor(self)
            call swap_screens(self)
            if (mode == 1049) then
                do r = 1, self%rows
                    call blank_line(self, self%lines(r))
                end do
            end if
        else
            if (mode == 1047 .or. mode == 1049) then
                do r = 1, self%rows
                    call blank_line(self, self%lines(r))
                end do
            end if
            call swap_screens(self)
            if (mode == 1049) call restore_cursor(self)
        end if
    end subroutine alt_screen

    ! ==================================================================
    ! printing

    !> A character through the current character set.
    pure integer(int32) function map_charset(set, cp)
        integer, intent(in) :: set   !! CS_ASCII, CS_DEC_GRAPHICS or CS_UK
        integer(int32), intent(in) :: cp   !! the character
        ! DEC Special Graphics for 0x5F..0x7E (line drawing)
        integer(int32), parameter :: dec(0:31) = [ &
            int(z'00A0', int32), int(z'25C6', int32), int(z'2592', int32), int(z'2409', int32), &
            int(z'240C', int32), int(z'240D', int32), int(z'240A', int32), int(z'00B0', int32), &
            int(z'00B1', int32), int(z'2424', int32), int(z'240B', int32), int(z'2518', int32), &
            int(z'2510', int32), int(z'250C', int32), int(z'2514', int32), int(z'253C', int32), &
            int(z'23BA', int32), int(z'23BB', int32), int(z'2500', int32), int(z'23BC', int32), &
            int(z'23BD', int32), int(z'251C', int32), int(z'2524', int32), int(z'2534', int32), &
            int(z'252C', int32), int(z'2502', int32), int(z'2264', int32), int(z'2265', int32), &
            int(z'03C0', int32), int(z'2260', int32), int(z'00A3', int32), int(z'00B7', int32)]
        map_charset = cp
        select case (set)
        case (CS_DEC_GRAPHICS)
            if (cp >= 95 .and. cp <= 126) map_charset = dec(cp - 95)
        case (CS_UK)
            if (cp == 35) map_charset = int(z'00A3', int32)
        end select
    end function map_charset

    !> Print a character at the cursor.
    subroutine screen_print(self, cp)
        class(screen_t), intent(inout) :: self   !! the screen
        integer(int32), intent(in) :: cp   !! the character (a code point)
        integer(int32) :: c
        integer :: w, col, n
        c = cp
        if (c < 128) c = map_charset(self%g(self%gl), c)
        w = char_width(c)
        if (w == 0) then
            call add_mark(self, c)
            return
        end if
        if (w < 0) w = 1
        self%last_char = c
        if (w > self%cols) return

        if (self%wrap_pending .and. self%autowrap) then
            self%lines(self%row)%wrapped = .true.
            call index_down(self)
            self%col = 1
        end if
        self%wrap_pending = .false.
        if (self%col + w - 1 > self%cols) then            ! a wide character in the last column
            if (self%autowrap) then
                call erase_cells(self, self%row, self%col, self%cols)
                self%lines(self%row)%wrapped = .true.
                call index_down(self)
                self%col = 1
            else
                self%col = self%cols - w + 1
            end if
        end if

        col = self%col
        associate (cells => self%lines(self%row)%cells)
            if (self%insert) then
                n = self%cols - col + 1 - w
                call split_wide(self, self%row, col, col)
                if (n > 0) cells(col + w:self%cols) = cells(col:col + n - 1)
                if (iand(cells(self%cols)%attr, ATTR_WIDE) /= 0) cells(self%cols) = blank_cell(self)
            end if
            call split_wide(self, self%row, col, col + w - 1)
            cells(col) = cell_t(c, self%fg, self%bg, self%attr, 0, 0)
            if (w == 2) then
                cells(col)%attr = ior(cells(col)%attr, ATTR_WIDE)
                cells(col + 1) = cell_t(0, self%fg, self%bg, ior(self%attr, ATTR_WIDE_CONT), 0, 0)
            end if
        end associate
        self%dirty(self%row) = .true.

        if (col + w > self%cols) then
            self%lines(self%row)%full = .true.
            self%col = self%cols
            self%wrap_pending = self%autowrap
        else
            self%col = col + w
        end if
    end subroutine screen_print

    !> A combining mark: add it to the character before the cursor.
    subroutine add_mark(self, cp)
        type(screen_t), intent(inout) :: self   !! the screen
        integer(int32), intent(in) :: cp   !! the combining mark
        integer :: c
        c = self%col
        if (.not. self%wrap_pending) c = c - 1
        if (c < 1) return
        associate (cell => self%lines(self%row)%cells(c))
            if (iand(cell%attr, ATTR_WIDE_CONT) /= 0 .and. c > 1) then
                call put(self%lines(self%row)%cells(c - 1))
            else
                call put(cell)
            end if
        end associate
        self%dirty(self%row) = .true.
    contains
        !> Store the mark in the cell's first free mark slot (a third mark is dropped).
        subroutine put(cell)
            type(cell_t), intent(inout) :: cell   !! the cell
            if (cell%mark1 == 0) then
                cell%mark1 = cp
            else if (cell%mark2 == 0) then
                cell%mark2 = cp
            end if
        end subroutine put
    end subroutine add_mark

    ! ==================================================================
    ! controls

    !> A C0 control: BEL, BS, HT, LF/VT/FF, CR, SO, SI (others are ignored).
    subroutine screen_execute(self, code)
        class(screen_t), intent(inout) :: self   !! the screen
        integer, intent(in) :: code   !! the control, 0..31
        select case (code)
        case (7)                                  ! BEL
            self%bells = self%bells + 1
        case (8)                                  ! BS
            if (self%wrap_pending) then
                self%wrap_pending = .false.
            else if (self%col > 1) then
                call move_to(self, self%row, self%col - 1)
            end if
        case (9)                                  ! HT
            call tab_forward(self, 1)
        case (10, 11, 12)                         ! LF, VT, FF
            call index_down(self)
            if (self%newline_mode) self%col = 1
        case (13)                                 ! CR
            self%col = 1
            self%wrap_pending = .false.
        case (14)                                 ! SO: G1
            self%gl = 1
        case (15)                                 ! SI: G0
            self%gl = 0
        end select
    end subroutine screen_execute

    !> CHT / HT: to the n-th next tab stop (or the last column).
    subroutine tab_forward(self, n)
        type(screen_t), intent(inout) :: self   !! the screen
        integer, intent(in) :: n   !! how many tab stops
        integer :: i, c
        c = self%col
        do i = 1, n
            do
                if (c >= self%cols) exit
                c = c + 1
                if (self%tabs(c)) exit
            end do
        end do
        call move_to(self, self%row, c)
    end subroutine tab_forward

    !> CBT: to the n-th previous tab stop (or the first column).
    subroutine tab_backward(self, n)
        type(screen_t), intent(inout) :: self   !! the screen
        integer, intent(in) :: n   !! how many tab stops
        integer :: i, c
        c = self%col
        do i = 1, n
            do
                if (c <= 1) exit
                c = c - 1
                if (self%tabs(c)) exit
            end do
        end do
        call move_to(self, self%row, c)
    end subroutine tab_backward

    ! ==================================================================
    ! escape sequences

    !> An ESC sequence: DECSC/DECRC, IND, NEL, HTS, RI, RIS, DECKPAM/DECKPNM, DECALN, and the G0/G1 character sets.
    subroutine screen_esc(self, intermediates, final)
        class(screen_t), intent(inout) :: self   !! the screen
        character(len=*), intent(in) :: intermediates   !! the intermediate bytes (0x20..0x2F)
        character, intent(in) :: final   !! the final byte
        integer :: r
        select case (intermediates)
        case ('')
            select case (final)
            case ('7')
                call save_cursor(self)
            case ('8')
                call restore_cursor(self)
            case ('D')
                call index_down(self)
            case ('E')
                call index_down(self)
                self%col = 1
            case ('H')
                self%tabs(self%col) = .true.
            case ('M')
                call reverse_index(self)
            case ('c')
                call self%reset()
            case ('=')
                self%app_keypad = .true.
            case ('>')
                self%app_keypad = .false.
            end select
        case ('#')
            if (final == '8') then                ! DECALN: fill with E
                do r = 1, self%rows
                    self%lines(r)%cells = cell_t(ch=69)
                    self%lines(r)%wrapped = .false.
                end do
                self%top = 1
                self%bottom = self%rows
                call move_to(self, 1, 1)
                call self%mark_all_dirty()
            end if
        case ('(', ')')
            r = merge(0, 1, intermediates == '(')
            select case (final)
            case ('0')
                self%g(r) = CS_DEC_GRAPHICS
            case ('A')
                self%g(r) = CS_UK
            case default
                self%g(r) = CS_ASCII
            end select
        end select
    end subroutine screen_esc

    !> An OSC string: 0 and 2 set the title; others are ignored.
    subroutine screen_osc(self, text)
        class(screen_t), intent(inout) :: self   !! the screen
        character(len=*), intent(in) :: text   !! the OSC string, "Ps;Pt"
        integer :: k, ps, ios
        k = index(text, ';')
        if (k <= 1) return
        read(text(1:k - 1), *, iostat=ios) ps
        if (ios /= 0) return
        select case (ps)
        case (0, 2)
            self%title = text(k + 1:)
            self%title_changed = .true.
        end select
    end subroutine screen_osc

    !> Append to the response.
    subroutine reply(self, s)
        type(screen_t), intent(inout) :: self   !! the screen
        character(len=*), intent(in) :: s   !! the bytes
        self%response = self%response // s
    end subroutine reply

    !> An integer as text.
    pure function itoa(i) result(s)
        integer, intent(in) :: i   !! the integer
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write(buf, '(I0)') i
        s = trim(buf)
    end function itoa

    !> A CSI sequence: cursor movement, erasing and editing, scrolling, SGR, modes, reports.
    subroutine screen_csi(self, prefix, params, intermediates, final)
        class(screen_t), intent(inout) :: self   !! the screen
        character, intent(in) :: prefix   !! '?', '>', '<', '=' or a blank
        type(vt_params), intent(in) :: params   !! the parameters
        character(len=*), intent(in) :: intermediates   !! the intermediate bytes (0x20..0x2F)
        character, intent(in) :: final   !! the final byte
        integer :: n, i, r, c
        character(len=*), parameter :: ESC = achar(27)

        if (len(intermediates) > 0) then
            if (intermediates == ' ' .and. final == 'q') then        ! DECSCUSR
                self%cursor_shape = params%get(1, 0, .false.)
            else if (intermediates == '!' .and. final == 'p') then   ! DECSTR
                call soft_reset(self)
            end if
            return
        end if

        if (prefix == '?') then
            select case (final)
            case ('h')
                call set_modes(self, params, .true., .true.)
            case ('l')
                call set_modes(self, params, .true., .false.)
            case ('J')
                call erase_display(self, params%get(1, 0, .false.))
            case ('K')
                call erase_line(self, params%get(1, 0, .false.))
            case ('n')
                if (params%get(1, 0) == 6) call reply(self, ESC//'[?'//itoa(report_row(self))//';'// &
                                                      itoa(self%col)//'R')
            end select
            return
        else if (prefix == '>') then
            if (final == 'c' .and. params%get(1, 0, .false.) == 0) call reply(self, ESC//'[>1;10;0c')   ! DA2
            return
        else if (prefix /= ' ') then
            return
        end if

        n = params%get(1, 1)
        select case (final)
        case ('@')                                ! ICH
            call insert_chars(self, n)
        case ('A')                                ! CUU
            if (self%row >= self%top) then
                call move_to(self, max(self%row - n, self%top), self%col)
            else
                call move_to(self, self%row - n, self%col)
            end if
        case ('B', 'e')                           ! CUD, VPR
            if (self%row <= self%bottom) then
                call move_to(self, min(self%row + n, self%bottom), self%col)
            else
                call move_to(self, self%row + n, self%col)
            end if
        case ('C', 'a')                           ! CUF, HPR
            call move_to(self, self%row, self%col + n)
        case ('D')                                ! CUB
            call move_to(self, self%row, self%col - n)
        case ('E')                                ! CNL
            call move_to(self, min(self%row + n, merge(self%bottom, self%rows, self%row <= self%bottom)), 1)
        case ('F')                                ! CPL
            call move_to(self, max(self%row - n, merge(self%top, 1, self%row >= self%top)), 1)
        case ('G', '`')                           ! CHA, HPA
            call move_to(self, self%row, n)
        case ('H', 'f')                           ! CUP, HVP
            call cursor_position(self, params%get(1, 1), params%get(2, 1))
        case ('I')                                ! CHT
            call tab_forward(self, n)
        case ('J')                                ! ED
            call erase_display(self, params%get(1, 0, .false.))
        case ('K')                                ! EL
            call erase_line(self, params%get(1, 0, .false.))
        case ('L')                                ! IL
            if (self%row >= self%top .and. self%row <= self%bottom) then
                call scroll_down(self, self%row, self%bottom, n)
                call move_to(self, self%row, 1)
            end if
        case ('M')                                ! DL
            if (self%row >= self%top .and. self%row <= self%bottom) then
                call scroll_up(self, self%row, self%bottom, n, .false.)
                call move_to(self, self%row, 1)
            end if
        case ('P')                                ! DCH
            call delete_chars(self, n)
        case ('S')                                ! SU
            call region_up(self, n)
        case ('T')                                ! SD (5 parameters: mouse highlight, ignored)
            if (params%n <= 1) call scroll_down(self, self%top, self%bottom, n)
        case ('X')                                ! ECH
            call erase_cells(self, self%row, self%col, self%col + n - 1)
            self%wrap_pending = .false.
        case ('Z')                                ! CBT
            call tab_backward(self, n)
        case ('b')                                ! REP
            if (self%last_char /= 0) then
                do i = 1, min(n, self%rows * self%cols)
                    call self%vt_print(self%last_char)
                end do
            end if
        case ('c')                                ! DA1: VT220 with ANSI color
            if (params%get(1, 0, .false.) == 0) call reply(self, ESC//'[?62;22c')
        case ('d')                                ! VPA
            if (self%origin) then
                call move_to(self, min(self%top + n - 1, self%bottom), self%col)
            else
                call move_to(self, n, self%col)
            end if
        case ('g')                                ! TBC
            select case (params%get(1, 0, .false.))
            case (0)
                self%tabs(self%col) = .false.
            case (3)
                self%tabs = .false.
            end select
        case ('h')
            call set_modes(self, params, .false., .true.)
        case ('l')
            call set_modes(self, params, .false., .false.)
        case ('m')
            call sgr(self, params)
        case ('n')                                ! DSR
            select case (params%get(1, 0, .false.))
            case (5)
                call reply(self, ESC//'[0n')
            case (6)
                call reply(self, ESC//'['//itoa(report_row(self))//';'//itoa(self%col)//'R')
            end select
        case ('r')                                ! DECSTBM
            r = params%get(1, 1)
            c = min(params%get(2, self%rows), self%rows)
            if (r < c) then
                self%top = r
                self%bottom = c
                call cursor_position(self, 1, 1)
            end if
        case ('s')                                ! SCOSC
            call save_cursor(self)
        case ('u')                                ! SCORC
            call restore_cursor(self)
        case ('t')                                ! window operations: report the size only
            if (params%get(1, 0, .false.) == 18) &
                call reply(self, ESC//'[8;'//itoa(self%rows)//';'//itoa(self%cols)//'t')
        end select
    end subroutine screen_csi

    !> The cursor row as DSR reports it (relative to the region in origin mode).
    integer function report_row(self)
        type(screen_t), intent(in) :: self   !! the screen
        report_row = self%row
        if (self%origin) report_row = self%row - self%top + 1
    end function report_row

    !> DECSTR: reset modes, the pen, the scroll region and the saved cursor (the screen is kept).
    subroutine soft_reset(self)
        type(screen_t), intent(inout) :: self   !! the screen
        self%insert = .false.
        self%origin = .false.
        self%autowrap = .true.
        self%cursor_visible = .true.
        self%app_cursor = .false.
        self%app_keypad = .false.
        self%top = 1
        self%bottom = self%rows
        self%fg = COLOR_DEFAULT
        self%bg = COLOR_DEFAULT
        self%attr = 0
        self%g = CS_ASCII
        self%gl = 0
        self%saved = saved_cursor_t()
        self%wrap_pending = .false.
    end subroutine soft_reset

    !> ED: erase below (0), above (1) or all (2) of the screen, or the scrollback (3).
    subroutine erase_display(self, mode)
        type(screen_t), intent(inout) :: self   !! the screen
        integer, intent(in) :: mode   !! 0, 1, 2 or 3
        integer :: r
        select case (mode)
        case (0)
            call erase_cells(self, self%row, self%col, self%cols)
            do r = self%row + 1, self%rows
                call erase_cells(self, r, 1, self%cols)
            end do
        case (1)
            do r = 1, self%row - 1
                call erase_cells(self, r, 1, self%cols)
            end do
            call erase_cells(self, self%row, 1, self%col)
        case (2)
            do r = 1, self%rows
                call erase_cells(self, r, 1, self%cols)
            end do
        case (3)
            call self%clear_scrollback()
        end select
        self%wrap_pending = .false.
    end subroutine erase_display

    !> EL: erase to the right of (0), to the left of (1) or all (2) of the cursor's row.
    subroutine erase_line(self, mode)
        type(screen_t), intent(inout) :: self   !! the screen
        integer, intent(in) :: mode   !! 0, 1 or 2
        select case (mode)
        case (0)
            call erase_cells(self, self%row, self%col, self%cols)
        case (1)
            call erase_cells(self, self%row, 1, self%col)
        case (2)
            call erase_cells(self, self%row, 1, self%cols)
        end select
        self%wrap_pending = .false.
    end subroutine erase_line

    !> ICH: insert n blank cells at the cursor, shifting the rest of the row right.
    subroutine insert_chars(self, n)
        type(screen_t), intent(inout) :: self   !! the screen
        integer, intent(in) :: n   !! how many cells
        integer :: k, c
        c = self%col
        k = min(n, self%cols - c + 1)
        call split_wide(self, self%row, c, c)
        associate (cells => self%lines(self%row)%cells)
            if (c + k <= self%cols) cells(c + k:self%cols) = cells(c:self%cols - k)
            cells(c:c + k - 1) = blank_cell(self)
            if (iand(cells(self%cols)%attr, ATTR_WIDE) /= 0) cells(self%cols) = blank_cell(self)
        end associate
        self%wrap_pending = .false.
        self%dirty(self%row) = .true.
    end subroutine insert_chars

    !> DCH: delete n cells at the cursor, shifting the rest of the row left.
    subroutine delete_chars(self, n)
        type(screen_t), intent(inout) :: self   !! the screen
        integer, intent(in) :: n   !! how many cells
        integer :: k, c
        c = self%col
        k = min(n, self%cols - c + 1)
        call split_wide(self, self%row, c, c + k - 1)
        associate (cells => self%lines(self%row)%cells)
            if (c + k <= self%cols) cells(c:self%cols - k) = cells(c + k:self%cols)
            cells(self%cols - k + 1:self%cols) = blank_cell(self)
        end associate
        self%wrap_pending = .false.
        self%dirty(self%row) = .true.
    end subroutine delete_chars

    !> SM/RM (ANSI modes) and DECSET/DECRST (private modes).
    subroutine set_modes(self, params, private, on)
        type(screen_t), intent(inout) :: self   !! the screen
        type(vt_params), intent(in) :: params   !! the mode numbers
        logical, intent(in) :: private, on   !! DEC private modes (CSI ?), and set (h) rather than reset (l)
        integer :: i, m
        do i = 1, params%n
            m = params%v(i)
            if (.not. private) then
                select case (m)
                case (4)
                    self%insert = on
                case (20)
                    self%newline_mode = on
                end select
                cycle
            end if
            select case (m)
            case (1)
                self%app_cursor = on
            case (5)
                if (self%reverse_video .neqv. on) call self%mark_all_dirty()
                self%reverse_video = on
            case (6)
                self%origin = on
                call cursor_position(self, 1, 1)
            case (7)
                self%autowrap = on
                if (.not. on) self%wrap_pending = .false.
            case (25)
                self%cursor_visible = on
                self%dirty(self%row) = .true.
            case (47, 1047, 1049)
                call alt_screen(self, on, m)
            case (1048)
                if (on) then
                    call save_cursor(self)
                else
                    call restore_cursor(self)
                end if
            case (1000, 1002, 1003)
                if (on) then
                    self%mouse_mode = m
                else if (self%mouse_mode == m) then
                    self%mouse_mode = MOUSE_OFF
                end if
            case (1004)
                self%focus_events = on
            case (1006)
                self%mouse_sgr = on
            case (2004)
                self%bracketed_paste = on
            case (2026)
                self%sync_output = on
            end select
        end do
    end subroutine set_modes

    !> SGR: colors and attributes.
    subroutine sgr(self, params)
        type(screen_t), intent(inout) :: self   !! the screen
        type(vt_params), intent(in) :: params   !! the SGR parameters
        integer :: i, p, color, used
        if (params%n == 0) then
            self%fg = COLOR_DEFAULT
            self%bg = COLOR_DEFAULT
            self%attr = 0
            return
        end if
        i = 1
        do while (i <= params%n)
            p = max(0, params%v(i))
            used = 1
            select case (p)
            case (0)
                self%fg = COLOR_DEFAULT
                self%bg = COLOR_DEFAULT
                self%attr = 0
            case (1)
                self%attr = ior(self%attr, ATTR_BOLD)
            case (2)
                self%attr = ior(self%attr, ATTR_FAINT)
            case (3)
                self%attr = ior(self%attr, ATTR_ITALIC)
            case (4)
                ! 4:0 is "no underline"; 4:1..4:5 are underline styles
                if (i < params%n .and. params%sub(i + 1)) then
                    if (params%v(i + 1) == 0) then
                        self%attr = iand(self%attr, not(ATTR_UNDERLINE))
                    else
                        self%attr = ior(self%attr, ATTR_UNDERLINE)
                    end if
                else
                    self%attr = ior(self%attr, ATTR_UNDERLINE)
                end if
            case (5, 6)
                self%attr = ior(self%attr, ATTR_BLINK)
            case (7)
                self%attr = ior(self%attr, ATTR_INVERSE)
            case (8)
                self%attr = ior(self%attr, ATTR_INVISIBLE)
            case (9)
                self%attr = ior(self%attr, ATTR_STRIKE)
            case (21)
                self%attr = ior(self%attr, ATTR_UNDERLINE)
            case (22)
                self%attr = iand(self%attr, not(ior(ATTR_BOLD, ATTR_FAINT)))
            case (23)
                self%attr = iand(self%attr, not(ATTR_ITALIC))
            case (24)
                self%attr = iand(self%attr, not(ATTR_UNDERLINE))
            case (25)
                self%attr = iand(self%attr, not(ATTR_BLINK))
            case (27)
                self%attr = iand(self%attr, not(ATTR_INVERSE))
            case (28)
                self%attr = iand(self%attr, not(ATTR_INVISIBLE))
            case (29)
                self%attr = iand(self%attr, not(ATTR_STRIKE))
            case (30:37)
                self%fg = p - 30
            case (38)
                call extended_color(params, i, color, used)
                if (color /= -2) self%fg = color
            case (39)
                self%fg = COLOR_DEFAULT
            case (40:47)
                self%bg = p - 40
            case (48)
                call extended_color(params, i, color, used)
                if (color /= -2) self%bg = color
            case (49)
                self%bg = COLOR_DEFAULT
            case (58)                              ! underline color: parsed, not shown
                call extended_color(params, i, color, used)
            case (90:97)
                self%fg = p - 90 + 8
            case (100:107)
                self%bg = p - 100 + 8
            end select
            ! skip sub-parameters that belong to this one
            i = i + used
            do while (i <= params%n)
                if (.not. params%sub(i)) exit
                i = i + 1
            end do
        end do
        self%attr = iand(self%attr, PEN_ATTRS)
    end subroutine sgr

    !> The color of `38;5;n`, `38;2;r;g;b`, `38:5:n`, `38:2::r:g:b` or
    !> `38:2:r:g:b` at parameter i: `color` (-2 if malformed) and the number
    !> of parameters `used` (counting the 38 itself; sub-parameters are
    !> skipped by the caller).
    subroutine extended_color(params, i, color, used)
        type(vt_params), intent(in) :: params   !! the SGR parameters
        integer, intent(in) :: i   !! where the 38, 48 or 58 is
        integer, intent(out) :: color, used   !! the color (-2: malformed), and parameters used (with the 38)
        integer :: nsub, k, base
        color = -2
        used = 1
        nsub = 0
        do k = i + 1, params%n
            if (.not. params%sub(k)) exit
            nsub = nsub + 1
        end do
        if (nsub > 0) then                        ! colon form
            select case (params%v(i + 1))
            case (5)
                if (nsub >= 2) color = idx(params%v(i + 2))
            case (2)
                base = i + 2
                if (nsub >= 5) base = i + 3        ! with a color-space id
                if (nsub >= 4) color = rgb(params%v(base), params%v(base + 1), params%v(base + 2))
            end select
            return
        end if
        if (i + 1 > params%n) return              ! semicolon form
        select case (params%v(i + 1))
        case (5)
            if (i + 2 <= params%n) then
                color = idx(params%v(i + 2))
                used = 3
            else
                used = 2
            end if
        case (2)
            if (i + 4 <= params%n) then
                color = rgb(params%v(i + 2), params%v(i + 3), params%v(i + 4))
                used = 5
            else
                used = params%n - i + 1
            end if
        case default
            used = 2
        end select
    contains
        !> A 256-color index, or -2 if out of range.
        integer function idx(v)
            integer, intent(in) :: v   !! the parameter
            idx = -2
            if (v >= 0 .and. v <= 255) idx = v
        end function idx
        !> A COLOR_RGB color from red, green and blue (clamped to 0..255).
        integer function rgb(r, g, b)
            integer, intent(in) :: r, g, b   !! the parameters
            rgb = COLOR_RGB + ishft(min(max(r, 0), 255), 16) + ishft(min(max(g, 0), 255), 8) + min(max(b, 0), 255)
        end function rgb
    end subroutine extended_color

end module fterm_screen
