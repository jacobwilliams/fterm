!> UTF-8 decoding and encoding, and the display width of characters.
!>
!> The decoder is incremental: it keeps its state between calls, so text can
!> arrive in arbitrary chunks (a multi-byte character split between two reads
!> of a pseudo-terminal). Invalid bytes decode to U+FFFD.
module fterm_utf8

    use iso_fortran_env, only: int32
    use fterm_width_table, only: zero_width, double_width
    implicit none
    private

    integer(int32), parameter, public :: REPLACEMENT_CHARACTER = int(z'FFFD', int32)

    !> Incremental UTF-8 decoder.
    type, public :: utf8_decoder
        integer :: need = 0                !! continuation bytes still expected
        integer :: seen = 0                !! continuation bytes received so far
        integer(int32) :: cp = 0           !! code point being assembled
        integer(int32) :: min_cp = 0       !! smallest valid value (to reject overlong forms)
    contains
        procedure :: feed => utf8_feed
        procedure :: reset => utf8_reset
        procedure :: pending => utf8_pending
    end type utf8_decoder

    public :: utf8_encode, utf8_decode, char_width

contains

    !> Forget a partly decoded character.
    elemental subroutine utf8_reset(self)
        class(utf8_decoder), intent(inout) :: self   !! the decoder
        self%need = 0
        self%seen = 0
        self%cp = 0
        self%min_cp = 0
    end subroutine utf8_reset

    !> True while a multi-byte character is incomplete.
    pure logical function utf8_pending(self)
        class(utf8_decoder), intent(in) :: self   !! the decoder
        utf8_pending = self%need > 0
    end function utf8_pending

    !> Decode one byte. Up to two code points come out (`n` of them in `out`):
    !> none while a character is incomplete, one normally, two when an invalid
    !> sequence is cut short by a byte that starts a new character (U+FFFD,
    !> then that character, or a second U+FFFD).
    pure subroutine utf8_feed(self, byte, out, n)
        class(utf8_decoder), intent(inout) :: self   !! the decoder
        integer, intent(in) :: byte          !! 0..255
        integer(int32), intent(out) :: out(2)   !! the code points that came out
        integer, intent(out) :: n   !! how many came out, 0..2
        n = 0
        out = 0
        if (self%need > 0) then
            if (iand(byte, 192) == 128) then        ! 10xxxxxx: continuation
                self%cp = ior(ishft(self%cp, 6), int(iand(byte, 63), int32))
                self%need = self%need - 1
                self%seen = self%seen + 1
                if (self%need == 0) then
                    n = 1
                    if (self%cp < self%min_cp .or. self%cp > int(z'10FFFF', int32) .or. &
                        (self%cp >= int(z'D800', int32) .and. self%cp <= int(z'DFFF', int32))) then
                        out(1) = REPLACEMENT_CHARACTER
                    else
                        out(1) = self%cp
                    end if
                end if
                return
            end if
            ! the sequence was cut short: replace it, then decode this byte afresh
            n = 1
            out(1) = REPLACEMENT_CHARACTER
            call self%reset()
        end if
        ! a lead byte
        if (byte < 128) then
            n = n + 1
            out(n) = int(byte, int32)
        else if (iand(byte, 224) == 192) then      ! 110xxxxx
            self%need = 1
            self%cp = int(iand(byte, 31), int32)
            self%min_cp = 128
        else if (iand(byte, 240) == 224) then      ! 1110xxxx
            self%need = 2
            self%cp = int(iand(byte, 15), int32)
            self%min_cp = 2048
        else if (iand(byte, 248) == 240) then      ! 11110xxx
            self%need = 3
            self%cp = int(iand(byte, 7), int32)
            self%min_cp = 65536
        else                                       ! stray continuation or invalid lead byte
            n = n + 1
            out(n) = REPLACEMENT_CHARACTER
        end if
        self%seen = 0
    end subroutine utf8_feed

    !> The UTF-8 encoding of a code point (U+FFFD for invalid ones).
    pure function utf8_encode(cp) result(s)
        integer(int32), intent(in) :: cp   !! the code point
        character(len=:), allocatable :: s
        integer(int32) :: c
        c = cp
        if (c < 0 .or. c > int(z'10FFFF', int32) .or. (c >= int(z'D800', int32) .and. c <= int(z'DFFF', int32))) &
            c = REPLACEMENT_CHARACTER
        if (c < 128) then
            s = achar(c)
        else if (c < 2048) then
            s = achar(ior(192, ishft(c, -6))) // achar(ior(128, iand(c, 63)))
        else if (c < 65536) then
            s = achar(ior(224, ishft(c, -12))) // achar(ior(128, iand(ishft(c, -6), 63))) // &
                achar(ior(128, iand(c, 63)))
        else
            s = achar(ior(240, ishft(c, -18))) // achar(ior(128, iand(ishft(c, -12), 63))) // &
                achar(ior(128, iand(ishft(c, -6), 63))) // achar(ior(128, iand(c, 63)))
        end if
    end function utf8_encode

    !> Decode a whole UTF-8 string into code points.
    pure function utf8_decode(s) result(cps)
        character(len=*), intent(in) :: s   !! UTF-8 text
        integer(int32), allocatable :: cps(:)
        type(utf8_decoder) :: d
        integer(int32) :: out(2), buf(len(s) + 1)
        integer :: i, n, k
        k = 0
        do i = 1, len(s)
            call d%feed(iachar(s(i:i)), out, n)
            buf(k + 1:k + n) = out(1:n)
            k = k + n
        end do
        if (d%pending()) then
            k = k + 1
            buf(k) = REPLACEMENT_CHARACTER
        end if
        cps = buf(1:k)
    end function utf8_decode

    !> The number of terminal columns a character takes: 0 (combining marks),
    !> 1 or 2 (wide East Asian characters and emoji); -1 for control characters.
    pure integer function char_width(cp)
        integer(int32), intent(in) :: cp   !! the code point
        if (cp < 32 .or. (cp >= 127 .and. cp < 160)) then
            char_width = -1
        else if (cp < 768) then
            char_width = 1                              ! fast path: Latin, no marks below U+0300
        else if (in_table(zero_width, cp)) then
            char_width = 0
        else if (in_table(double_width, cp)) then
            char_width = 2
        else
            char_width = 1
        end if
    end function char_width

    !> Binary search of a sorted table of (first, last) ranges.
    pure logical function in_table(table, cp)
        integer(int32), intent(in) :: table(:, :)   !! the ranges, (first, last) per column, sorted
        integer(int32), intent(in) :: cp   !! the code point
        integer :: lo, hi, mid
        in_table = .false.
        lo = 1
        hi = size(table, 2)
        if (cp < table(1, 1) .or. cp > table(2, hi)) return
        do while (lo <= hi)
            mid = (lo + hi) / 2
            if (cp < table(1, mid)) then
                hi = mid - 1
            else if (cp > table(2, mid)) then
                lo = mid + 1
            else
                in_table = .true.
                return
            end if
        end do
    end function in_table

end module fterm_utf8
