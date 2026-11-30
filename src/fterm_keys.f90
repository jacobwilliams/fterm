!> The bytes a key sends to the program, as xterm sends them.
!>
!> Plain Fortran: key codes are Qt's values (Qt::Key), so a Qt key event's
!> `key()` can be passed as it is, but this module does not use Qt.
!> Modifiers are fterm's own bits (MOD_*): the widget maps the platform's
!> modifiers to them (on macOS, Qt reports the Control key as Meta).
module fterm_keys

    implicit none
    private

    ! ---- modifiers
    integer, parameter, public :: MOD_SHIFT = 1, MOD_ALT = 2, MOD_CTRL = 4, MOD_META = 8, MOD_KEYPAD = 16

    ! ---- key codes (Qt::Key values)
    integer, parameter, public :: KEY_ESCAPE = int(z'01000000'), KEY_TAB = int(z'01000001'), &
        KEY_BACKTAB = int(z'01000002'), KEY_BACKSPACE = int(z'01000003'), KEY_RETURN = int(z'01000004'), &
        KEY_ENTER = int(z'01000005'), KEY_INSERT = int(z'01000006'), KEY_DELETE = int(z'01000007'), &
        KEY_HOME = int(z'01000010'), KEY_END = int(z'01000011'), KEY_LEFT = int(z'01000012'), &
        KEY_UP = int(z'01000013'), KEY_RIGHT = int(z'01000014'), KEY_DOWN = int(z'01000015'), &
        KEY_PAGEUP = int(z'01000016'), KEY_PAGEDOWN = int(z'01000017'), &
        KEY_SHIFT = int(z'01000020'), KEY_CONTROL = int(z'01000021'), KEY_META = int(z'01000022'), &
        KEY_ALT = int(z'01000023'), KEY_CAPSLOCK = int(z'01000024'), KEY_NUMLOCK = int(z'01000025'), &
        KEY_F1 = int(z'01000030'), KEY_F12 = int(z'0100003B'), KEY_F35 = int(z'01000052'), &
        KEY_SPACE = 32, KEY_A = 65, KEY_Z = 90

    character(len=*), parameter :: ESC = achar(27), CSI = achar(27) // '['

    public :: key_bytes, paste_bytes, is_modifier_key

contains

    !> True for keys that only modify others (Shift, Ctrl, ...): they send nothing.
    pure logical function is_modifier_key(key)
        integer, intent(in) :: key   !! a Qt::Key code
        is_modifier_key = key == KEY_SHIFT .or. key == KEY_CONTROL .or. key == KEY_META .or. &
                          key == KEY_ALT .or. key == KEY_CAPSLOCK .or. key == KEY_NUMLOCK .or. &
                          key == int(z'01001103') .or. key == int(z'01001104')   ! AltGr, Super
    end function is_modifier_key

    !> An integer as text.
    pure function itoa(i) result(s)
        integer, intent(in) :: i   !! the integer
        character(len=:), allocatable :: s
        character(len=12) :: buf
        write(buf, '(I0)') i
        s = trim(buf)
    end function itoa

    !> xterm's modifier parameter: 1 + Shift(1) + Alt(2) + Ctrl(4) + Meta(8).
    pure integer function mod_param(mods)
        integer, intent(in) :: mods   !! MOD_* bits
        mod_param = 1 + iand(mods, MOD_SHIFT + MOD_ALT + MOD_CTRL + MOD_META)
    end function mod_param

    !> The bytes to send for a key press: `key` (a Qt::Key value), `mods`
    !> (MOD_* bits), `text` (the UTF-8 text the key produces, possibly empty).
    !> `app_cursor` and `app_keypad` are the screen's DECCKM and DECKPAM
    !> modes, `newline_mode` its LNM. Empty if the key sends nothing.
    pure function key_bytes(key, mods, text, app_cursor, app_keypad, newline_mode) result(s)
        integer, intent(in) :: key, mods   !! the key (a Qt::Key code) and its modifiers (MOD_* bits)
        character(len=*), intent(in) :: text   !! the text the key produces (UTF-8), possibly empty
        logical, intent(in) :: app_cursor   !! application cursor keys (DECCKM) are on
        logical, intent(in), optional :: app_keypad, newline_mode
            !! application keypad (DECKPAM) and newline mode (LNM) are on
        character(len=:), allocatable :: s
        logical :: shift, alt, ctrl, keypad, lnm, akp
        integer :: m, c

        shift = iand(mods, MOD_SHIFT) /= 0
        alt = iand(mods, MOD_ALT) /= 0
        ctrl = iand(mods, MOD_CTRL) /= 0
        keypad = iand(mods, MOD_KEYPAD) /= 0
        akp = .false.
        if (present(app_keypad)) akp = app_keypad
        lnm = .false.
        if (present(newline_mode)) lnm = newline_mode
        m = mod_param(mods)
        s = ''
        if (is_modifier_key(key)) return

        select case (key)
        case (KEY_UP)
            s = cursor_key('A')
        case (KEY_DOWN)
            s = cursor_key('B')
        case (KEY_RIGHT)
            s = cursor_key('C')
        case (KEY_LEFT)
            s = cursor_key('D')
        case (KEY_HOME)
            s = cursor_key('H')
        case (KEY_END)
            s = cursor_key('F')
        case (KEY_INSERT)
            s = tilde(2)
        case (KEY_DELETE)
            s = tilde(3)
        case (KEY_PAGEUP)
            s = tilde(5)
        case (KEY_PAGEDOWN)
            s = tilde(6)
        case (KEY_F1:KEY_F1 + 3)                  ! F1..F4: SS3 P..S
            if (m == 1) then
                s = ESC // 'O' // achar(iachar('P') + key - KEY_F1)
            else
                s = CSI // '1;' // itoa(m) // achar(iachar('P') + key - KEY_F1)
            end if
        case (KEY_F1 + 4:KEY_F12)
            s = tilde(fkey_code(key - KEY_F1 + 1))
        case (KEY_BACKSPACE)
            if (ctrl) then
                s = achar(8)
            else
                s = achar(127)
            end if
            if (alt) s = ESC // s
        case (KEY_RETURN, KEY_ENTER)
            if (keypad .and. akp .and. key == KEY_ENTER) then
                s = ESC // 'OM'
            else if (lnm) then
                s = achar(13) // achar(10)
            else
                s = achar(13)
            end if
            if (alt) s = ESC // s
        case (KEY_TAB)
            if (shift) then
                s = CSI // 'Z'
            else
                s = achar(9)
                if (alt) s = ESC // s
            end if
        case (KEY_BACKTAB)
            s = CSI // 'Z'
        case (KEY_ESCAPE)
            s = ESC
            if (alt) s = ESC // s
        case default
            if (key >= int(z'01000000')) then     ! other special keys: send their text, if any
                s = text
                return
            end if
            if (keypad .and. akp) then
                s = keypad_key(key)
                if (len(s) > 0) return
            end if
            if (ctrl) then
                c = ctrl_char(key)
                if (c >= 0) then
                    s = achar(c)
                    if (alt) s = ESC // s
                    return
                end if
            end if
            s = text
            if (len(s) == 0 .and. key >= 32 .and. key < 127) s = achar(key)
            if (alt .and. len(s) > 0) s = ESC // s
        end select
    contains
        !> Arrows, Home and End: CSI x, SS3 x in application cursor mode, CSI 1;m x with modifiers.
        pure function cursor_key(final) result(r)
            character, intent(in) :: final   !! the final letter: A, B, C, D (arrows), H (Home), F (End)
            character(len=:), allocatable :: r
            if (m > 1) then
                r = CSI // '1;' // itoa(m) // final
            else if (app_cursor) then
                r = ESC // 'O' // final
            else
                r = CSI // final
            end if
        end function cursor_key
        !> CSI n ~ or CSI n ; m ~.
        pure function tilde(n) result(r)
            integer, intent(in) :: n   !! the key's number in CSI n ~
            character(len=:), allocatable :: r
            if (m > 1) then
                r = CSI // itoa(n) // ';' // itoa(m) // '~'
            else
                r = CSI // itoa(n) // '~'
            end if
        end function tilde
    end function key_bytes

    !> The number in CSI n ~ for F5..F12.
    pure integer function fkey_code(f)
        integer, intent(in) :: f   !! the function key number, 5..12
        integer, parameter :: codes(5:12) = [15, 17, 18, 19, 20, 21, 23, 24]
        fkey_code = codes(f)
    end function fkey_code

    !> The C0 control Ctrl+key sends, or -1.
    pure integer function ctrl_char(key)
        integer, intent(in) :: key   !! a Qt::Key code
        ctrl_char = -1
        select case (key)
        case (KEY_A:KEY_Z)
            ctrl_char = key - KEY_A + 1
        case (97:122)                             ! a..z
            ctrl_char = key - 97 + 1
        case (KEY_SPACE, 64, 50)                  ! Ctrl+Space, Ctrl+@, Ctrl+2: NUL
            ctrl_char = 0
        case (91, 51)                             ! [ 3
            ctrl_char = 27
        case (92, 52)                             ! \ 4
            ctrl_char = 28
        case (93, 53)                             ! ] 5
            ctrl_char = 29
        case (94, 54)                             ! ^ 6
            ctrl_char = 30
        case (95, 55, 47)                         ! _ 7 /
            ctrl_char = 31
        case (63, 56)                             ! ? 8
            ctrl_char = 127
        end select
    end function ctrl_char

    !> Keypad keys in application keypad mode (SS3 sequences), or ''.
    pure function keypad_key(key) result(s)
        integer, intent(in) :: key   !! a Qt::Key code
        character(len=:), allocatable :: s
        s = ''
        select case (key)
        case (48:57)                              ! 0..9: SS3 p..y
            s = ESC // 'O' // achar(iachar('p') + key - 48)
        case (42)
            s = ESC // 'Oj'
        case (43)
            s = ESC // 'Ok'
        case (44)
            s = ESC // 'Ol'
        case (45)
            s = ESC // 'Om'
        case (46)
            s = ESC // 'On'
        case (47)
            s = ESC // 'Oo'
        case (61)
            s = ESC // 'OX'
        end select
    end function keypad_key

    !> The bytes to send for pasted text: line ends become CR (as a typed
    !> Enter), and with bracketed paste the text is wrapped in CSI 200~ ...
    !> CSI 201~ (with any CSI 201~ inside it removed, so the paste cannot end early).
    pure function paste_bytes(text, bracketed) result(s)
        character(len=*), intent(in) :: text   !! the pasted text (UTF-8)
        logical, intent(in) :: bracketed   !! bracketed paste mode (2004) is on
        character(len=:), allocatable :: s
        character(len=:), allocatable :: t
        integer :: i, k
        allocate(character(len=len(text)) :: t)
        k = 0
        i = 1
        do while (i <= len(text))
            if (text(i:i) == achar(13)) then
                k = k + 1
                t(k:k) = achar(13)
                if (i < len(text)) then
                    if (text(i + 1:i + 1) == achar(10)) i = i + 1    ! CR LF -> CR
                end if
            else if (text(i:i) == achar(10)) then
                k = k + 1
                t(k:k) = achar(13)
            else if (bracketed .and. i + 5 <= len(text)) then
                if (text(i:i + 5) == CSI // '201~') then
                    i = i + 6
                    cycle
                end if
                k = k + 1
                t(k:k) = text(i:i)
            else
                k = k + 1
                t(k:k) = text(i:i)
            end if
            i = i + 1
        end do
        if (bracketed) then
            s = CSI // '200~' // t(1:k) // CSI // '201~'
        else
            s = t(1:k)
        end if
    end function paste_bytes

end module fterm_keys
