!> fterm -- a terminal emulator library for Fortran programs.
!>
!> `use fterm` gives everything:
!>
!> - QtfTerminal (fterm_widget): a Qt widget running a program in a terminal;
!> - session_t (fterm_session): a program on a pseudo-terminal and its screen;
!> - screen_t (fterm_screen): the xterm-compatible emulator (no GUI);
!> - pty_t (fterm_pty): the pseudo-terminal;
!> - key_bytes, paste_bytes (fterm_keys): what keys send;
!> - utf8_* and char_width (fterm_utf8).
!>
!> Programs without a GUI can use the lower modules directly; they do not use Qt.
module fterm

    use fterm_utf8
    use fterm_vt
    use fterm_screen
    use fterm_keys
    use fterm_pty
    use fterm_session
    use fterm_widget
    implicit none
    public

    character(len=*), parameter :: fterm_version = '0.1.0'

end module fterm
