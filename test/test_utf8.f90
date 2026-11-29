!> UTF-8 decoding and encoding, and character widths.
program test_utf8

    use iso_fortran_env, only: int32
    use fterm_utf8
    use fterm_testing
    implicit none

    integer(int32), allocatable :: cps(:)
    character(len=:), allocatable :: s
    type(utf8_decoder) :: d
    integer(int32) :: out(2)
    integer :: n, i, k
    integer(int32), parameter :: samples(*) = [int(z'41', int32), int(z'E9', int32), int(z'7FF', int32), &
        int(z'800', int32), int(z'4E2D', int32), int(z'FFFD', int32), int(z'10000', int32), &
        int(z'1F600', int32), int(z'10FFFF', int32)]
    integer(int32), parameter :: FFFD = REPLACEMENT_CHARACTER

    ! ---- round trips
    do i = 1, size(samples)
        s = utf8_encode(samples(i))
        cps = utf8_decode(s)
        call check(size(cps) == 1, 'round trip: one code point')
        if (size(cps) == 1) call check(cps(1) == samples(i), 'round trip value')
    end do
    call check(len(utf8_encode(int(z'41', int32))) == 1, 'ASCII: 1 byte')
    call check(len(utf8_encode(int(z'E9', int32))) == 2, 'U+00E9: 2 bytes')
    call check(len(utf8_encode(int(z'4E2D', int32))) == 3, 'U+4E2D: 3 bytes')
    call check(len(utf8_encode(int(z'1F600', int32))) == 4, 'U+1F600: 4 bytes')
    call check(utf8_encode(int(z'D800', int32)) == utf8_encode(FFFD), 'surrogate encodes as U+FFFD')

    ! ---- invalid input
    cps = utf8_decode(achar(128))
    call check(size(cps) == 1 .and. cps(1) == FFFD, 'stray continuation byte')
    cps = utf8_decode(achar(195)//'A')               ! a lead byte cut short by ASCII
    call check(size(cps) == 2, 'cut short: two code points')
    if (size(cps) == 2) call check(cps(1) == FFFD .and. cps(2) == 65, 'cut short: U+FFFD then A')
    cps = utf8_decode(achar(192)//achar(175))        ! overlong '/'
    call check(size(cps) == 1 .and. cps(1) == FFFD, 'overlong form rejected')
    cps = utf8_decode(achar(237)//achar(160)//achar(128))   ! encoded surrogate
    call check(size(cps) == 1 .and. cps(1) == FFFD, 'encoded surrogate rejected')
    cps = utf8_decode(achar(255)//'B')
    call check(size(cps) == 2 .and. cps(1) == FFFD .and. cps(2) == 66, 'invalid byte 0xFF')
    cps = utf8_decode(achar(228)//achar(184))        ! incomplete at the end
    call check(size(cps) == 1 .and. cps(1) == FFFD, 'incomplete at the end')

    ! ---- incremental: a 4-byte character one byte at a time
    s = utf8_encode(int(z'1F600', int32))
    k = 0
    do i = 1, len(s)
        call d%feed(iachar(s(i:i)), out, n)
        if (i < len(s)) call check(n == 0 .and. d%pending(), 'incremental: pending')
        k = k + n
    end do
    call check(k == 1 .and. out(1) == int(z'1F600', int32), 'incremental: complete')

    ! ---- widths
    call check(char_width(int(z'41', int32)) == 1, 'width of A')
    call check(char_width(int(z'07', int32)) == -1, 'width of BEL')
    call check(char_width(int(z'0301', int32)) == 0, 'combining acute: 0')
    call check(char_width(int(z'200B', int32)) == 0, 'zero width space: 0')
    call check(char_width(int(z'00AD', int32)) == 1, 'soft hyphen: 1')
    call check(char_width(int(z'4E2D', int32)) == 2, 'CJK: 2')
    call check(char_width(int(z'AC00', int32)) == 2, 'Hangul syllable: 2')
    call check(char_width(int(z'FF21', int32)) == 2, 'fullwidth A: 2')
    call check(char_width(int(z'1F600', int32)) == 2, 'emoji: 2')
    call check(char_width(int(z'2500', int32)) == 1, 'box drawing: 1')
    call check(char_width(int(z'E9', int32)) == 1, 'e acute: 1')
    call check(char_width(int(z'3400', int32)) == 2, 'CJK extension A: 2')

    call finish('test_utf8')

end program test_utf8
