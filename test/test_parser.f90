!> The escape-sequence parser: byte strings -> actions. Every case is also
!> fed in two parts, split at every byte position, and must give the same actions.
module test_parser_log

    use iso_fortran_env, only: int32
    use fterm_vt
    use fterm_utf8, only: utf8_encode
    implicit none

    !> Records the actions as text: P(chars) X(code) C(...) E(...) O(...).
    type, extends(vt_handler) :: recorder
        character(len=:), allocatable :: log
        logical :: in_print = .false.
    contains
        procedure :: vt_print => rec_print
        procedure :: vt_execute => rec_execute
        procedure :: vt_csi => rec_csi
        procedure :: vt_esc => rec_esc
        procedure :: vt_osc => rec_osc
    end type recorder

contains

    subroutine end_print(self)
        class(recorder), intent(inout) :: self
        if (self%in_print) self%log = self%log // ')'
        self%in_print = .false.
    end subroutine end_print

    subroutine rec_print(self, cp)
        class(recorder), intent(inout) :: self
        integer(int32), intent(in) :: cp
        if (.not. self%in_print) self%log = self%log // 'P('
        self%in_print = .true.
        self%log = self%log // utf8_encode(cp)
    end subroutine rec_print

    subroutine rec_execute(self, code)
        class(recorder), intent(inout) :: self
        integer, intent(in) :: code
        character(len=8) :: buf
        call end_print(self)
        write(buf, '(I0)') code
        self%log = self%log // 'X(' // trim(buf) // ')'
    end subroutine rec_execute

    subroutine rec_csi(self, prefix, params, intermediates, final)
        class(recorder), intent(inout) :: self
        character, intent(in) :: prefix
        type(vt_params), intent(in) :: params
        character(len=*), intent(in) :: intermediates
        character, intent(in) :: final
        character(len=16) :: buf
        integer :: i
        call end_print(self)
        self%log = self%log // 'C(' // trim(prefix)
        do i = 1, params%n
            if (i > 1) self%log = self%log // merge(':', ',', params%sub(i))
            if (params%v(i) < 0) then
                self%log = self%log // '-'
            else
                write(buf, '(I0)') params%v(i)
                self%log = self%log // trim(buf)
            end if
        end do
        self%log = self%log // '|' // intermediates // final // ')'
    end subroutine rec_csi

    subroutine rec_esc(self, intermediates, final)
        class(recorder), intent(inout) :: self
        character(len=*), intent(in) :: intermediates
        character, intent(in) :: final
        call end_print(self)
        self%log = self%log // 'E(' // intermediates // final // ')'
    end subroutine rec_esc

    subroutine rec_osc(self, text)
        class(recorder), intent(inout) :: self
        character(len=*), intent(in) :: text
        call end_print(self)
        self%log = self%log // 'O(' // text // ')'
    end subroutine rec_osc

    !> The actions for `bytes`, fed in parts split at `cut` (0: in one piece).
    function actions(bytes, cut) result(log)
        character(len=*), intent(in) :: bytes
        integer, intent(in) :: cut
        character(len=:), allocatable :: log
        type(vt_parser) :: p
        type(recorder) :: r
        r%log = ''
        if (cut <= 0) then
            call p%feed(bytes, r)
        else
            call p%feed(bytes(1:cut), r)
            call p%feed(bytes(cut + 1:), r)
        end if
        call end_print(r)
        log = r%log
    end function actions

end module test_parser_log

program test_parser

    use test_parser_log
    use fterm_testing
    implicit none

    character(len=*), parameter :: ESC = achar(27), BEL = achar(7)

    call case('hello', 'P(hello)', 'text')
    call case('a'//achar(13)//achar(10)//'b', 'P(a)X(13)X(10)P(b)', 'controls')
    call case(ESC//'[H', 'C(|H)', 'CSI without parameters')
    call case(ESC//'[12;34H', 'C(12,34|H)', 'CSI with parameters')
    call case(ESC//'[;5H', 'C(-,5|H)', 'missing parameter')
    call case(ESC//'[1;H', 'C(1,-|H)', 'trailing separator')
    call case(ESC//'[?1049h', 'C(?1049|h)', 'private prefix')
    call case(ESC//'[>c', 'C(>|c)', 'prefix without parameters')
    call case(ESC//'[38:2::255:0:10m', 'C(38:2:-:255:0:10|m)', 'colon sub-parameters')
    call case(ESC//'[38;5;196m', 'C(38,5,196|m)', 'semicolon parameters')
    call case(ESC//'[2 q', 'C(2| q)', 'CSI intermediate')
    call case(ESC//'[!p', 'C(|!p)', 'DECSTR')
    call case(ESC//'[99999999m', 'C(65535|m)', 'clamped parameter')
    call case(ESC//'[1?2h'//'x', 'P(x)', 'prefix in the middle: ignored')
    call case(ESC//'[1'//achar(10)//'A', 'X(10)C(1|A)', 'control inside CSI')
    call case(ESC//'7'//ESC//'8', 'E(7)E(8)', 'ESC sequences')
    call case(ESC//'(0', 'E((0)', 'ESC with intermediate')
    call case(ESC//'#8', 'E(#8)', 'DECALN')
    call case(ESC//']0;title'//BEL//'x', 'O(0;title)P(x)', 'OSC ended by BEL')
    call case(ESC//']2;caf'//achar(195)//achar(169)//ESC//'\'//'y', 'O(2;caf'//achar(195)//achar(169)//')E(\)P(y)', &
              'OSC ended by ST, with UTF-8')
    call case(ESC//'P1;2|abc'//ESC//'\'//'z', 'E(\)P(z)', 'DCS ignored')
    call case(ESC//'_apc'//ESC//'\'//'z', 'E(\)P(z)', 'APC ignored')
    call case(ESC//'[1;2'//achar(24)//'w', 'P(w)', 'CAN cancels')
    call case(ESC//'[1;2'//achar(26)//'w', 'P(?w)', 'SUB cancels and prints ?')
    call case(ESC//'[1'//ESC//'[2A', 'C(2|A)', 'ESC restarts')
    call case(achar(228)//achar(184)//achar(173), 'P('//achar(228)//achar(184)//achar(173)//')', 'UTF-8 text')
    call case(achar(228)//ESC//'[A', 'P('//achar(239)//achar(191)//achar(189)//')C(|A)', &
              'UTF-8 cut by ESC: U+FFFD')
    call case('a'//achar(127)//'b', 'P(ab)', 'DEL ignored')
    call case(ESC//'[1;2;3;4;5;6;7;8;9;10;11;12;13;14;15;16;17;18;19;20;21;22;23;24;25;26;27;28;29;30;31;32;33;34m', &
              'C(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31,32|m)', &
              'too many parameters: the first 32')

    call finish('test_parser')

contains

    subroutine case(bytes, expected, what)
        character(len=*), intent(in) :: bytes, expected, what
        integer :: k
        logical :: same
        call check_str(actions(bytes, 0), expected, what)
        same = .true.
        do k = 1, len(bytes) - 1
            if (actions(bytes, k) /= expected) then
                same = .false.
                call check_str(actions(bytes, k), expected, what//' (split)')
                exit
            end if
        end do
        call check(same, what//': same when split at every byte')
    end subroutine case

end program test_parser
