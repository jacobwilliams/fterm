!> The escape-sequence parser: a byte-driven state machine after the DEC ANSI
!> parser described at vt100.net ("A parser for DEC's ANSI-compatible video
!> terminals"), adapted to UTF-8 (bytes 0x80..0xFF are text, not C1 controls).
!>
!> The parser turns bytes into actions, delivered to a `vt_handler`:
!> print a character, execute a C0 control, dispatch an ESC, CSI or OSC
!> sequence. It keeps its state between calls of `feed`, because output
!> arrives in arbitrary chunks. DCS, SOS, PM and APC strings are parsed and
!> ignored.
module fterm_vt

    use iso_fortran_env, only: int32
    use fterm_utf8, only: utf8_decoder, REPLACEMENT_CHARACTER
    implicit none
    private

    integer, parameter, public :: VT_MAX_PARAMS = 32       !! further parameters are dropped
    integer, parameter, public :: VT_MAX_OSC = 4096        !! longer OSC strings are cut
    integer, parameter, public :: VT_PARAM_MAX = 65535     !! parameter values are clamped to this

    ! parser states
    integer, parameter :: S_GROUND = 0, S_ESCAPE = 1, S_ESCAPE_INTERMEDIATE = 2, &
                          S_CSI_ENTRY = 3, S_CSI_PARAM = 4, S_CSI_INTERMEDIATE = 5, S_CSI_IGNORE = 6, &
                          S_DCS_ENTRY = 7, S_DCS_PARAM = 8, S_DCS_INTERMEDIATE = 9, &
                          S_DCS_PASSTHROUGH = 10, S_DCS_IGNORE = 11, S_OSC_STRING = 12, &
                          S_SOS_PM_APC_STRING = 13

    !> The parameters of a CSI sequence. A missing parameter is -1 (use the
    !> default); `sub(i)` is true when parameter i followed a colon (a
    !> sub-parameter, as in `38:2::255:0:0`).
    type, public :: vt_params
        integer :: n = 0                              !! number of parameters
        integer :: v(VT_MAX_PARAMS) = -1              !! values (-1: missing)
        logical :: sub(VT_MAX_PARAMS) = .false.       !! follows a ':'
    contains
        procedure :: get => params_get
    end type vt_params

    !> Receives the parser's actions. Extend it and implement the procedures.
    type, abstract, public :: vt_handler
    contains
        !> A printable character (a Unicode code point).
        procedure(vt_print_iface), deferred :: vt_print
        !> A C0 control character (0..31, or 127 is never sent).
        procedure(vt_execute_iface), deferred :: vt_execute
        !> A CSI sequence: `ESC [ prefix params intermediates final`; prefix is
        !> one of '<', '=', '>', '?' or a blank.
        procedure(vt_csi_iface), deferred :: vt_csi
        !> An escape sequence: `ESC intermediates final`.
        procedure(vt_esc_iface), deferred :: vt_esc
        !> An operating-system command: `ESC ] text BEL` or `ESC ] text ESC \`.
        procedure(vt_osc_iface), deferred :: vt_osc
    end type vt_handler

    abstract interface
        !> Print a character.
        subroutine vt_print_iface(self, cp)
            import :: vt_handler, int32
            implicit none
            class(vt_handler), intent(inout) :: self   !! the handler
            integer(int32), intent(in) :: cp   !! the character (a code point)
        end subroutine vt_print_iface
        !> Execute a C0 control.
        subroutine vt_execute_iface(self, code)
            import :: vt_handler
            implicit none
            class(vt_handler), intent(inout) :: self   !! the handler
            integer, intent(in) :: code   !! the control, 0..31
        end subroutine vt_execute_iface
        !> Dispatch a CSI sequence.
        subroutine vt_csi_iface(self, prefix, params, intermediates, final)
            import :: vt_handler, vt_params
            implicit none
            class(vt_handler), intent(inout) :: self   !! the handler
            character, intent(in) :: prefix   !! '?', '>', '<', '=' or a blank
            type(vt_params), intent(in) :: params   !! the parameters
            character(len=*), intent(in) :: intermediates   !! the intermediate bytes (0x20..0x2F)
            character, intent(in) :: final   !! the final byte
        end subroutine vt_csi_iface
        !> Dispatch an ESC sequence.
        subroutine vt_esc_iface(self, intermediates, final)
            import :: vt_handler
            implicit none
            class(vt_handler), intent(inout) :: self   !! the handler
            character(len=*), intent(in) :: intermediates   !! the intermediate bytes (0x20..0x2F)
            character, intent(in) :: final   !! the final byte
        end subroutine vt_esc_iface
        !> Dispatch an OSC string.
        subroutine vt_osc_iface(self, text)
            import :: vt_handler
            implicit none
            class(vt_handler), intent(inout) :: self   !! the handler
            character(len=*), intent(in) :: text   !! the string, without ESC ] and its terminator
        end subroutine vt_osc_iface
    end interface

    !> The parser's state.
    type, public :: vt_parser
        integer :: state = S_GROUND
        type(utf8_decoder) :: utf8
        type(vt_params) :: params
        logical :: in_param = .false.        !! digits of the current parameter seen (or a separator)
        character :: prefix = ' '
        character(len=2) :: inter = ''
        integer :: ninter = 0
        logical :: inter_overflow = .false.
        character(len=VT_MAX_OSC) :: osc = ''
        integer :: nosc = 0
    contains
        procedure :: feed => parser_feed
        procedure :: reset => parser_reset
    end type vt_parser

contains

    !> Parameter i, or `default` if it is missing or zero (as most sequences
    !> treat 0 like a missing parameter, pass `zero_is_default=.false.` for
    !> those that don't).
    pure integer function params_get(self, i, default, zero_is_default)
        class(vt_params), intent(in) :: self   !! the parameters
        integer, intent(in) :: i, default   !! which parameter (1-based), and the value if it is missing
        logical, intent(in), optional :: zero_is_default   !! treat 0 as missing (default: true)
        logical :: zd
        zd = .true.
        if (present(zero_is_default)) zd = zero_is_default
        params_get = default
        if (i < 1 .or. i > self%n) return
        if (self%v(i) < 0) return
        if (zd .and. self%v(i) == 0) return
        params_get = self%v(i)
    end function params_get

    !> Back to the ground state, forgetting any partial sequence.
    subroutine parser_reset(self)
        class(vt_parser), intent(inout) :: self   !! the parser
        self%state = S_GROUND
        call self%utf8%reset()
        call clear(self)
    end subroutine parser_reset

    !> Forget the parameters, prefix and intermediates of a sequence (vt100.net: clear).
    subroutine clear(self)
        type(vt_parser), intent(inout) :: self   !! the parser
        self%params = vt_params()
        self%in_param = .false.
        self%prefix = ' '
        self%inter = ''
        self%ninter = 0
        self%inter_overflow = .false.
    end subroutine clear

    !> Keep an intermediate byte (vt100.net: collect); more than two mark the sequence as invalid.
    subroutine collect(self, c)
        type(vt_parser), intent(inout) :: self   !! the parser
        character, intent(in) :: c   !! the intermediate byte
        if (self%ninter < len(self%inter)) then
            self%ninter = self%ninter + 1
            self%inter(self%ninter:self%ninter) = c
        else
            self%inter_overflow = .true.
        end if
    end subroutine collect

    !> A parameter byte: a digit, ';' or ':'.
    subroutine param(self, b)
        type(vt_parser), intent(inout) :: self   !! the parser
        integer, intent(in) :: b   !! the byte: a digit, ';' or ':'
        integer :: n
        if (self%params%n == 0) self%params%n = 1      ! the first parameter starts implicitly
        n = self%params%n
        if (b == 59 .or. b == 58) then                 ! ';' or ':'
            if (n < VT_MAX_PARAMS) then
                self%params%n = n + 1
                self%params%v(n + 1) = -1
                self%params%sub(n + 1) = b == 58
            else
                self%params%n = VT_MAX_PARAMS + 1      ! overflow: ignore the rest
            end if
        else if (n <= VT_MAX_PARAMS) then
            if (self%params%v(n) < 0) self%params%v(n) = 0
            self%params%v(n) = min(VT_PARAM_MAX, self%params%v(n) * 10 + (b - 48))
        end if
    end subroutine param

    !> Hand a complete CSI sequence to the handler (unless it was invalid).
    subroutine csi_dispatch(self, h, b)
        type(vt_parser), intent(inout) :: self   !! the parser
        class(vt_handler), intent(inout) :: h   !! the handler
        integer, intent(in) :: b   !! the final byte
        if (self%inter_overflow) return
        self%params%n = min(self%params%n, VT_MAX_PARAMS)
        call h%vt_csi(self%prefix, self%params, self%inter(1:self%ninter), achar(b))
    end subroutine csi_dispatch

    !> Add a byte to the OSC string (cut at VT_MAX_OSC bytes).
    subroutine osc_put(self, b)
        type(vt_parser), intent(inout) :: self   !! the parser
        integer, intent(in) :: b   !! the byte
        if (self%nosc < VT_MAX_OSC) then
            self%nosc = self%nosc + 1
            self%osc(self%nosc:self%nosc) = achar(b)
        end if
    end subroutine osc_put

    !> Feed bytes to the parser, which calls the handler's procedures.
    subroutine parser_feed(self, bytes, h)
        class(vt_parser), intent(inout) :: self   !! the parser
        character(len=*), intent(in) :: bytes   !! the program's output
        class(vt_handler), intent(inout) :: h   !! receives the actions
        integer :: i
        do i = 1, len(bytes)
            call step(self, iachar(bytes(i:i)), h)
        end do
    end subroutine parser_feed

    !> One byte.
    subroutine step(self, b, h)
        type(vt_parser), intent(inout) :: self   !! the parser
        integer, intent(in) :: b   !! the byte
        class(vt_handler), intent(inout) :: h   !! receives the actions
        integer(int32) :: cps(2)
        integer :: n, k

        ! anywhere: CAN and SUB cancel a sequence, ESC starts a new one
        if (b == 24 .or. b == 26 .or. b == 27) then
            if (self%utf8%pending()) then
                call self%utf8%reset()
                call h%vt_print(REPLACEMENT_CHARACTER)
            end if
            if (self%state == S_OSC_STRING) call h%vt_osc(self%osc(1:self%nosc))
            if (b == 27) then
                self%state = S_ESCAPE
                call clear(self)
            else
                if (b == 26 .and. self%state /= S_GROUND) call h%vt_print(int(63, int32))  ! '?'
                self%state = S_GROUND
            end if
            return
        end if

        select case (self%state)

        case (S_GROUND)
            if (b >= 128 .or. self%utf8%pending()) then
                call self%utf8%feed(b, cps, n)
                do k = 1, n
                    if (cps(k) < 32) then
                        call h%vt_execute(int(cps(k)))
                    else if (cps(k) /= 127) then
                        call h%vt_print(cps(k))
                    end if
                end do
            else if (b < 32) then
                call h%vt_execute(b)
            else if (b /= 127) then
                call h%vt_print(int(b, int32))
            end if

        case (S_ESCAPE)
            if (b < 32) then
                call h%vt_execute(b)
            else if (b <= 47) then                  ! 0x20..0x2F
                call collect(self, achar(b))
                self%state = S_ESCAPE_INTERMEDIATE
            else if (b == 91) then                  ! [
                call clear(self)
                self%state = S_CSI_ENTRY
            else if (b == 93) then                  ! ]
                self%nosc = 0
                self%state = S_OSC_STRING
            else if (b == 80) then                  ! P
                call clear(self)
                self%state = S_DCS_ENTRY
            else if (b == 88 .or. b == 94 .or. b == 95) then   ! X ^ _
                self%state = S_SOS_PM_APC_STRING
            else if (b < 127) then
                call h%vt_esc(self%inter(1:self%ninter), achar(b))
                self%state = S_GROUND
            end if                                  ! DEL and 8-bit bytes: ignored

        case (S_ESCAPE_INTERMEDIATE)
            if (b < 32) then
                call h%vt_execute(b)
            else if (b <= 47) then
                call collect(self, achar(b))
            else if (b < 127) then
                if (.not. self%inter_overflow) call h%vt_esc(self%inter(1:self%ninter), achar(b))
                self%state = S_GROUND
            end if

        case (S_CSI_ENTRY, S_CSI_PARAM)
            if (b < 32) then
                call h%vt_execute(b)
            else if (b <= 47) then
                call collect(self, achar(b))
                self%state = S_CSI_INTERMEDIATE
            else if (b <= 59) then                  ! 0-9 : ;
                call param(self, b)
                self%state = S_CSI_PARAM
            else if (b <= 63) then                  ! < = > ?
                if (self%state == S_CSI_ENTRY) then
                    self%prefix = achar(b)
                    self%state = S_CSI_PARAM
                else
                    self%state = S_CSI_IGNORE
                end if
            else if (b < 127) then
                call csi_dispatch(self, h, b)
                self%state = S_GROUND
            end if

        case (S_CSI_INTERMEDIATE)
            if (b < 32) then
                call h%vt_execute(b)
            else if (b <= 47) then
                call collect(self, achar(b))
            else if (b <= 63) then
                self%state = S_CSI_IGNORE
            else if (b < 127) then
                call csi_dispatch(self, h, b)
                self%state = S_GROUND
            end if

        case (S_CSI_IGNORE)
            if (b < 32) then
                call h%vt_execute(b)
            else if (b >= 64 .and. b < 127) then
                self%state = S_GROUND
            end if

        case (S_DCS_ENTRY, S_DCS_PARAM)
            if (b <= 31) then
                continue                            ! ignored
            else if (b <= 47) then
                self%state = S_DCS_INTERMEDIATE
            else if (b <= 59) then
                self%state = S_DCS_PARAM
            else if (b <= 63) then
                self%state = merge(S_DCS_PARAM, S_DCS_IGNORE, self%state == S_DCS_ENTRY)
            else if (b < 127) then
                self%state = S_DCS_PASSTHROUGH      ! (hook: DCS is not supported)
            end if

        case (S_DCS_INTERMEDIATE)
            if (b >= 48 .and. b <= 63) then
                self%state = S_DCS_IGNORE
            else if (b >= 64 .and. b < 127) then
                self%state = S_DCS_PASSTHROUGH
            end if

        case (S_DCS_PASSTHROUGH, S_DCS_IGNORE, S_SOS_PM_APC_STRING)
            continue                                ! everything up to ST is ignored

        case (S_OSC_STRING)
            if (b == 7) then                        ! BEL ends it (xterm)
                call h%vt_osc(self%osc(1:self%nosc))
                self%state = S_GROUND
            else if (b >= 32) then                  ! text, including UTF-8 bytes
                call osc_put(self, b)
            end if

        end select
    end subroutine step

end module fterm_vt
