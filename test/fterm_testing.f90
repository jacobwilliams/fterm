!> Checks for the tests: each prints PASS/FAIL; `finish` stops with status 1
!> if any failed.
module fterm_testing

    use iso_fortran_env, only: output_unit
    implicit none
    private

    integer, save :: failures = 0, passes = 0

    public :: check, check_str, check_int, finish, visible

contains

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(len=*), intent(in) :: what
        if (ok) then
            passes = passes + 1
        else
            failures = failures + 1
            write(output_unit, '(A)') 'FAIL: '//what
            flush(output_unit)
        end if
    end subroutine check

    subroutine check_str(got, expected, what)
        character(len=*), intent(in) :: got, expected, what
        call check(got == expected .and. len(got) == len(expected), what)
        if (got /= expected .or. len(got) /= len(expected)) then
            write(output_unit, '(A)') '      got:      "'//visible(got)//'"'
            write(output_unit, '(A)') '      expected: "'//visible(expected)//'"'
        end if
    end subroutine check_str

    subroutine check_int(got, expected, what)
        integer, intent(in) :: got, expected
        character(len=*), intent(in) :: what
        call check(got == expected, what)
        if (got /= expected) write(output_unit, '(A,I0,A,I0)') '      got: ', got, '  expected: ', expected
    end subroutine check_int

    !> Control characters shown as \e, \n, \r, \xNN.
    function visible(s) result(v)
        character(len=*), intent(in) :: s
        character(len=:), allocatable :: v
        character(len=4) :: buf
        integer :: i, c
        v = ''
        do i = 1, len(s)
            c = iachar(s(i:i))
            select case (c)
            case (27)
                v = v // '\e'
            case (10)
                v = v // '\n'
            case (13)
                v = v // '\r'
            case (0:9, 11, 12, 14:26, 28:31, 127)
                write(buf, '(A,Z2.2)') '\x', c
                v = v // buf
            case default
                v = v // s(i:i)
            end select
        end do
    end function visible

    subroutine finish(name)
        character(len=*), intent(in) :: name
        write(output_unit, '(A,I0,A,I0,A)') name//': ', passes, ' passed, ', failures, ' failed'
        flush(output_unit)
        if (failures > 0) error stop 1
    end subroutine finish

end module fterm_testing
