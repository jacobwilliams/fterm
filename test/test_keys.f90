!> Keys -> the bytes sent to the program.
program test_keys

    use fterm_keys
    use fterm_testing
    implicit none

    character(len=*), parameter :: ESC = achar(27), CSI = achar(27)//'['

    call check_str(key_bytes(65, 0, 'a', .false.), 'a', 'letter')
    call check_str(key_bytes(65, MOD_SHIFT, 'A', .false.), 'A', 'shifted letter')
    call check_str(key_bytes(int(z'E9'), 0, achar(195)//achar(169), .false.), achar(195)//achar(169), 'UTF-8 text')
    call check_str(key_bytes(65, MOD_ALT, 'a', .false.), ESC//'a', 'Alt sends ESC first')
    call check_str(key_bytes(67, MOD_CTRL, '', .false.), achar(3), 'Ctrl+C')
    call check_str(key_bytes(67, MOD_CTRL, achar(3), .false.), achar(3), 'Ctrl+C with control text')
    call check_str(key_bytes(KEY_SPACE, MOD_CTRL, ' ', .false.), achar(0), 'Ctrl+Space: NUL')
    call check_str(key_bytes(91, MOD_CTRL, '', .false.), ESC, 'Ctrl+[')
    call check_str(key_bytes(65, MOD_CTRL + MOD_ALT, '', .false.), ESC//achar(1), 'Ctrl+Alt+A')

    call check_str(key_bytes(KEY_UP, 0, '', .false.), CSI//'A', 'Up')
    call check_str(key_bytes(KEY_UP, 0, '', .true.), ESC//'OA', 'Up, application cursor keys')
    call check_str(key_bytes(KEY_UP, MOD_CTRL, '', .true.), CSI//'1;5A', 'Ctrl+Up')
    call check_str(key_bytes(KEY_LEFT, MOD_SHIFT, '', .false.), CSI//'1;2D', 'Shift+Left')
    call check_str(key_bytes(KEY_RIGHT, MOD_ALT, '', .false.), CSI//'1;3C', 'Alt+Right')
    call check_str(key_bytes(KEY_HOME, 0, '', .false.), CSI//'H', 'Home')
    call check_str(key_bytes(KEY_END, 0, '', .true.), ESC//'OF', 'End, application mode')
    call check_str(key_bytes(KEY_INSERT, 0, '', .false.), CSI//'2~', 'Insert')
    call check_str(key_bytes(KEY_DELETE, 0, '', .false.), CSI//'3~', 'Delete')
    call check_str(key_bytes(KEY_PAGEUP, 0, '', .false.), CSI//'5~', 'PgUp')
    call check_str(key_bytes(KEY_PAGEDOWN, MOD_CTRL, '', .false.), CSI//'6;5~', 'Ctrl+PgDn')
    call check_str(key_bytes(KEY_F1, 0, '', .false.), ESC//'OP', 'F1')
    call check_str(key_bytes(KEY_F1 + 3, MOD_SHIFT, '', .false.), CSI//'1;2S', 'Shift+F4')
    call check_str(key_bytes(KEY_F1 + 4, 0, '', .false.), CSI//'15~', 'F5')
    call check_str(key_bytes(KEY_F12, 0, '', .false.), CSI//'24~', 'F12')
    call check_str(key_bytes(KEY_F1 + 9, MOD_CTRL, '', .false.), CSI//'21;5~', 'Ctrl+F10')

    call check_str(key_bytes(KEY_BACKSPACE, 0, '', .false.), achar(127), 'Backspace: DEL')
    call check_str(key_bytes(KEY_BACKSPACE, MOD_ALT, '', .false.), ESC//achar(127), 'Alt+Backspace')
    call check_str(key_bytes(KEY_RETURN, 0, achar(13), .false.), achar(13), 'Enter: CR')
    call check_str(key_bytes(KEY_RETURN, 0, achar(13), .false., newline_mode=.true.), achar(13)//achar(10), &
                   'Enter in LNM')
    call check_str(key_bytes(KEY_ENTER, MOD_KEYPAD, achar(13), .false., app_keypad=.true.), ESC//'OM', &
                   'keypad Enter, application keypad')
    call check_str(key_bytes(49, MOD_KEYPAD, '1', .false., app_keypad=.true.), ESC//'Oq', 'keypad 1, application keypad')
    call check_str(key_bytes(49, MOD_KEYPAD, '1', .false.), '1', 'keypad 1, numeric keypad')
    call check_str(key_bytes(KEY_TAB, 0, achar(9), .false.), achar(9), 'Tab')
    call check_str(key_bytes(KEY_BACKTAB, MOD_SHIFT, '', .false.), CSI//'Z', 'Shift+Tab')
    call check_str(key_bytes(KEY_ESCAPE, 0, ESC, .false.), ESC, 'Escape')
    call check_str(key_bytes(KEY_SHIFT, MOD_SHIFT, '', .false.), '', 'Shift alone sends nothing')

    call check_str(paste_bytes('a'//achar(10)//'b', .false.), 'a'//achar(13)//'b', 'paste: LF becomes CR')
    call check_str(paste_bytes('a'//achar(13)//achar(10)//'b', .false.), 'a'//achar(13)//'b', 'paste: CR LF becomes CR')
    call check_str(paste_bytes('x', .true.), CSI//'200~x'//CSI//'201~', 'bracketed paste')
    call check_str(paste_bytes('a'//CSI//'201~b', .true.), CSI//'200~ab'//CSI//'201~', &
                   'bracketed paste cannot be ended early')

    call finish('test_keys')

end program test_keys
