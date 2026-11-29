# fterm: a terminal for Fortran programs

fterm is a terminal emulator library written in Fortran:

- a **pseudo-terminal**, to run a shell or another interactive program;
- a **VT/xterm emulator**, which turns the program's output into a screen of
  character cells;
- **`QtfTerminal`**, a Qt widget that shows the screen and sends the user's
  keys back, built on [qt-fortran](https://github.com/jacobwilliams/qt-fortran).

Its first user is the terminal panel of the Fortran port of
[VibeFPMGUI](https://github.com/jacobwilliams/VibeFPMGUI). In the Python
version that panel uses `pyte` and a hand-written pseudo-terminal wrapper.

*Plan written 2026-11-17, while qt-fortran's bindings for VibeFPMGUI were
being finished.*

## Decisions

| Topic | Decision |
|---|---|
| Packaging | One fpm package, `fterm`, with modules for each layer. It depends on qt-fortran, so building it needs Qt (through qt-fortran's `fpm_qt.py`). The pseudo-terminal and emulator modules don't use Qt, so they can be split into their own package later if non-GUI users appear. |
| Language | Modern Fortran (2008/2018), with a small C file for the platform calls (`forkpty`, `ioctl`, ConPTY) that standard Fortran can't make. No other C or C++ code. |
| Platforms | Linux, macOS and Windows 10 1809+ (ConPTY), the same as qt-fortran. |
| Compilers | gfortran 15 first, which matches qt-fortran's CI; ifx afterwards. |
| Emulation target | xterm-compatible, as described in xterm's *ctlseqs* document, with `TERM=xterm-256color`. This is enough for shells, `git`, `fpm`, editors (vim, nano) and full-screen tools (htop, less). |
| Parser design | The DEC ANSI parser state machine described at vt100.net ("A parser for DEC's ANSI-compatible video terminals"), written from that description. Use other emulators (libvterm, xterm.js, alacritty's vte) only as references for behavior, and don't copy code, so the license stays clean. |
| License | MIT, like qt-fortran. |
| Environment | pixi, with the same toolchain as qt-fortran (conda-forge Qt, gfortran, fpm, a C/C++ compiler, pkg-config). |

## Architecture

```
QtfTerminal (fterm_widget)   Qt widget: paints the screen, maps keys, selection,
     |                        scrollback, clipboard, resizing
     |  uses qt-fortran: QtfWidget, QPainter, QFontMetrics, QClipboard,
     |  QSocketNotifier (Unix), QWinEventNotifier (Windows), QTimer
     v
fterm_session                 ties a pty to a screen: output -> parser -> screen;
     |                        keys -> pty; resize both; exit status
     +--> fterm_pty            spawn, read, write, resize, kill, wait
     |      fterm_pty_c.c      forkpty / ioctl(TIOCSWINSZ) / waitpid (Unix);
     |                         CreatePseudoConsole / ResizePseudoConsole (Windows)
     +--> fterm_vt             parser state machine (bytes -> actions)
     +--> fterm_screen         cells, cursor, modes, scroll region, alternate
     |                         screen, scrollback, dirty lines
     +--> fterm_keys           key + modifiers + mode -> bytes to send
     +--> fterm_utf8           UTF-8 decoding, character width (wcwidth table)
```

Only `fterm_widget` (and `fterm_session`'s event-loop hookup) uses Qt.
The other modules are plain Fortran and can be tested without a GUI.

### Pseudo-terminal (`fterm_pty`)

- **Unix:** `forkpty()` starts the program with its own terminal. In the
  child, set `TERM=xterm-256color` and the working directory, then
  `execvp`. The parent:
  - makes the master descriptor non-blocking;
  - reads it from a `QSocketNotifier(fd, QSocketNotifier_Read)` slot;
  - writes keys to it;
  - resizes it with `ioctl(TIOCSWINSZ)`;
  - collects the exit status with `waitpid(WNOHANG)`.

  On Linux `forkpty` is in libutil (link `util`); on macOS it's in libSystem.
- **Windows:** ConPTY (`CreatePseudoConsole`), with the child started by
  `CreateProcessW` and a `STARTUPINFOEXW` attribute list; `ResizePseudoConsole`
  and `ClosePseudoConsole`. To read output without a thread, create the
  output pipe as an overlapped named pipe and watch the `OVERLAPPED` event with
  `QWinEventNotifier`; each notification completes one read and starts the
  next. A reader thread (`QThread_create`) is the fallback if overlapped I/O
  proves awkward.
- **C interface:** a few functions with plain C types, called through
  `bind(C)`:

  ```c
  int  fterm_pty_spawn(const char *program, const char *const *argv, const char *const *envp,
                       const char *cwd, int rows, int cols, fterm_pty **pty);
  long fterm_pty_read(fterm_pty *pty, char *buf, long size);    // -1: would block / closed
  long fterm_pty_write(fterm_pty *pty, const char *buf, long size);
  int  fterm_pty_resize(fterm_pty *pty, int rows, int cols);
  int  fterm_pty_poll_exit(fterm_pty *pty, int *status);         // 1 when exited
  void fterm_pty_kill(fterm_pty *pty);
  void fterm_pty_close(fterm_pty *pty);
  intptr_t fterm_pty_notify_handle(fterm_pty *pty);              // fd (Unix) or event HANDLE (Windows)
  ```

### Emulator (`fterm_vt`, `fterm_screen`)

- **Parser:** a byte-driven state machine (ground, escape, CSI entry/param/
  intermediate, OSC string, DCS passthrough, ...). It produces actions
  (print, execute a C0 control, a CSI or ESC dispatch with its parameters,
  OSC). It keeps its state between calls, because output arrives in arbitrary
  chunks.
- **Screen:** a grid of cells, each holding a code point (`int32`), foreground
  and background colors (default, 16-color, 256-color, or 24-bit RGB) and
  attribute bits (bold, faint, italic, underline, blink, inverse, invisible,
  strikethrough, wide, wide-continuation). It also keeps:
  - the cursor and the saved cursor (DECSC/DECRC);
  - the scroll region (DECSTBM);
  - tab stops;
  - modes: auto-wrap, origin, insert, application cursor keys (DECCKM),
    application keypad, bracketed paste (2004), cursor visible (25);
  - the alternate screen (47/1047/1049);
  - scrollback (a ring buffer of lines, with a configurable limit);
  - a dirty-line set, so the widget repaints only what changed.
- **First feature set:**
  - C0 controls: BEL, BS, HT, LF/VT/FF, CR.
  - Cursor movement: CUU, CUD, CUF, CUB, CNL, CPL, CHA, CUP/HVP, VPA, HPA.
  - Erasing and editing: ED and EL (0/1/2, and 3 for scrollback), ICH, DCH,
    ECH, IL, DL.
  - Scrolling: SU, SD, IND, NEL, RI.
  - SGR, including 38/48 with `;5;n` and `;2;r;g;b`.
  - DECSTBM, DECSET/DECRST for the modes above, DECSC/DECRC, RIS, DECSTR.
  - Reports that programs wait for: DSR 5n and 6n (cursor position),
    DA1/DA2 (device attributes).
  - OSC 0/2 (window title).
  - Parse and ignore DCS, and any sequence it doesn't support.
- **Later:**
  - mouse reporting (1000/1002/1003 with SGR 1006 coordinates) and focus
    events (1004);
  - OSC 8 hyperlinks, OSC 7 (current directory), OSC 52 (clipboard, opt-in);
  - synchronized output (2026);
  - DECSCUSR (cursor shape);
  - reflowing wrapped lines on resize.
- **Unicode:** decode UTF-8 incrementally, using U+FFFD for invalid bytes.
  Take character widths from a generated table (East Asian Wide/Fullwidth
  and emoji: 2; combining marks: 0) built from the Unicode data files by a
  small script kept in the repository. Store combining marks on the
  previous cell; a cell holds one base character plus a short list of marks.

### Keys (`fterm_keys`)

Map a key (Qt key code, modifiers and text) and the screen's modes to the
bytes to send:

- Printable text is sent as UTF-8; Alt sends ESC first.
- Ctrl+letter sends a C0 control; Ctrl+Space sends NUL.
- Arrows, Home and End send `ESC [ A`, or `ESC O A` in application cursor
  mode, with xterm's modifier parameter (`ESC [ 1 ; 5 A` for Ctrl+Up).
- Insert, Delete, PgUp, PgDn and F1–F12 send xterm's sequences.
- Backspace sends DEL (0x7f); Enter sends CR; Shift+Tab sends `ESC [ Z`.
- A paste is wrapped in `ESC [ 200 ~` … `ESC [ 201 ~` when bracketed paste is
  on.

### Widget (`fterm_widget`: `QtfTerminal`)

- **Structure:** a Fortran type holding a `QtfWidget`, a session, the font
  and its cell size, a selection, the scrollback position and a cursor-blink
  timer. It connects the `QtfWidget`'s paint, key, mouse, wheel and resize
  events.
- **Painting:**
  - a monospace font (`QFontDatabase_fixedFamily()`), with the cell size
    from `QFontMetrics`;
  - draw runs of cells with the same attributes with one `drawText` each;
  - backgrounds first, then text, underline and strikethrough lines, the
    selection, and the cursor (block when focused, outline otherwise);
  - repaint only dirty lines;
  - colors from a 16-color palette (configurable, so the app's themes can
    set it), the 256-color cube and grays, and 24-bit colors.
- **Size:** on resize, compute rows and columns from the cell size and resize
  the screen and the pseudo-terminal. The size hint comes from a requested
  80×24 (`QtfWidget%setSizeHint`).
- **Mouse:**
  - drag selects text; double-click selects a word, triple-click a line;
  - copying puts the selection on the clipboard (`QClipboard`, and on Linux
    the selection buffer);
  - the middle button pastes on Linux;
  - the wheel scrolls back, or sends arrow keys in the alternate screen;
  - mouse reporting goes to the program when it asks for it.
- **Keys:**
  - copy is Ctrl+Shift+C (Cmd+C on macOS) and paste Ctrl+Shift+V (Cmd+V);
  - all other keys go through `fterm_keys`;
  - Tab and Shift+Tab must reach the terminal, not move focus (see the
    qt-fortran requirements).
- **API for applications** (VibeFPMGUI's terminal panel):

  ```fortran
  term = QtfTerminal(parent)
  call term%start('/bin/zsh', [character(len=4) :: '-l'], cwd=project_dir)   ! or the user's $SHELL
  call term%sendText('fpm run'//achar(13))
  call term%titleChanged%connect(on_title, state)
  call term%finished%connect(on_exit, state)        ! exit code
  call term%setColors(palette)                      ! from the app's theme
  call term%setScrollbackLines(10000)
  ```

  It also has `bell`, `clear`, `copy`, `paste`, `selectAll`, `scrollToBottom`
  and `isRunning`.

## Repository layout

```
fterm/
  fpm.toml                 # depends on qt-fortran (git, pinned to a tag or commit)
  pixi.toml                # same toolchain as qt-fortran; tasks: build, test, example
  README.md
  LICENSE
  src/
    fterm.f90              # the public module (re-exports)
    fterm_utf8.f90
    fterm_width_table.f90  # generated
    fterm_vt.f90
    fterm_screen.f90
    fterm_keys.f90
    fterm_pty.f90          # bind(C) wrappers
    fterm_pty_c.c          # Unix and Windows (#ifdef _WIN32)
    fterm_session.f90
    fterm_widget.f90       # QtfTerminal
  tools/
    gen_width_table.py     # from Unicode's EastAsianWidth.txt and emoji data
  test/
    test_utf8.f90
    test_parser.f90        # byte strings -> actions
    test_screen.f90        # byte strings -> grid contents, cursor, modes
    test_keys.f90
    test_pty.f90           # spawn `sh -c 'printf ...'` / `cmd /c echo`, read the output
    test_widget.f90        # offscreen: feed output, check rows/cols and grabbed pixels
    fixtures/              # recorded output of real programs (ls --color, vim, htop, git log)
  example/
    terminal.f90           # a window with a QtfTerminal running the user's shell
```

Building the Qt parts uses qt-fortran's helper from the dependency tree:
`python build/dependencies/qt-fortran/tools/fpm_qt.py build` (or a pixi task
that runs it). On Linux, add the `util` library for `forkpty`, e.g.
`[features] default.linux.link-time-flags = "-lutil"`, as qt-fortran does for
its C++ runtime.

## Testing

- **The emulator is fully headless:**
  - feed byte strings and compare the screen with expected text and
    attributes, the cursor and the modes;
  - feed every test also split at every byte position, to catch state bugs
    at chunk boundaries;
  - recorded fixtures from real programs, captured with `script` on Unix,
    must replay to a known final screen.
- **vttest:** run it by hand in the example (menus 1–3 for cursor movement,
  screen features and character sets) before each release. Record which
  screens pass in the README.
- **Pseudo-terminal:**
  - spawn a short command and read its output;
  - check that the child sees a terminal (`test -t 0`) and the right size
    (`stty size`);
  - check the exit status, and that `kill` works.

  Windows gets the same tests through `cmd /c`.
- **Widget:** with `QT_QPA_PLATFORM=offscreen`, feed output directly (no
  child), then check the rows and columns after a resize and a few grabbed
  pixels for colors and the cursor. Check key mapping by sending synthetic
  key events (`QCoreApplication_sendEvent`).
- **CI:** GitHub Actions on Linux, macOS and Windows, with pixi, matching
  qt-fortran's CI.

## Milestones

1. **Scaffold.** Repository, pixi, fpm with the qt-fortran dependency, CI on
   three platforms, an empty widget in the example.
2. **Emulator.** UTF-8 and widths, the parser and the screen with the first
   feature set, scrollback, and the fixture tests. No GUI yet.
3. **Unix pseudo-terminal and session.** `forkpty`, non-blocking I/O
   through `QSocketNotifier`, resize, exit status.
4. **Widget on Unix.** Painting, keys, resize, selection and clipboard,
   scrollback with the wheel, cursor blink. Milestone: the example runs zsh,
   vim, htop, less, `git log` and `fpm build` correctly.
5. **Windows.** ConPTY with overlapped pipes and `QWinEventNotifier`, the
   Windows key differences, CI. Milestone: the same programs' Windows
   equivalents (cmd, PowerShell, vim) work.
6. **Polish.** Mouse reporting, hyperlinks (OSC 8), search in scrollback,
   reflow on resize, themes from a QPalette, and performance (large outputs
   such as `cat` of a big file; coalesce repaints with a short timer).
7. **VibeFPMGUI integration.** The terminal panel of the Fortran port uses
   `QtfTerminal`. Until then the port uses a plain `QProcess` console.

## What it needs from qt-fortran

Already there:
- `QtfWidget`, with paint, key, mouse, wheel and resize events and
  `setSizeHint`;
- `QPainter`, with text, rectangles, lines and fonts;
- `QFontMetrics`, `QFontDatabase_fixedFamily` and `QClipboard`;
- `QSocketNotifier` and `QWinEventNotifier`;
- `QTimer` and `QThread_create`;
- `QKeyEvent` (`key`, `modifiers`, `text`, `isAutoRepeat`) and `QMouseEvent`.

Likely additions (add them to qt-fortran when a milestone needs them):
- **Tab and Shift+Tab:** `QWidget` uses them to move focus before
  `keyPressEvent` runs, so a `QtfWidget` probably never sees them. Check
  first. qt-fortran then needs a way for a `QtfWidget` to keep Tab (an
  override of `focusNextPrevChild` or `event`, set with something like
  `setTabFocus(.false.)`).
- **Input methods** (Chinese, Japanese, Korean input, dead keys on some
  layouts): `QInputMethodEvent` and `Qt::WA_InputMethodEnabled` /
  `inputMethodQuery` on `QtfWidget`.
- **Faster painting** if needed: drawing a whole line of mixed attributes
  with one call, or `QStaticText`.
- **Middle-click paste on Linux:** the X11 selection clipboard
  (`QClipboard::Selection` mode).

## Risks

- **Performance:** painting from Fortran a run at a time should be fast
  enough at 200×60. Large outputs need parsing in bulk and coalesced
  repaints. Measure early (milestone 4).
- **Character widths and emoji:** terminals and programs disagree on some
  widths. Follow xterm and current wcwidth, and accept small differences.
- **Windows ConPTY:** it reformats output and resizes the screen itself, and
  older Windows 10 builds have bugs. Support Windows 10 1809+ and test on
  Windows 11.
- **Compiler bugs:** gfortran 15 has produced internal compiler errors in
  qt-fortran on structure constructors with allocatable character
  components. Keep cell types plain (integers only).
- **qt-fortran is in early development:** pin it to a tag or commit, and
  update deliberately.

## Open questions

- **The name:** check that `fterm` is free on GitHub, the fpm registry and
  conda-forge (`fortty` is the fallback).
- Should `QtfTerminal` keep the `Qtf` prefix, which marks qt-fortran's own
  classes, or use an fterm name such as `fterm_terminal`?
- Scrollback storage: a fixed ring of cell lines (simple), or compressed
  runs (less memory for long histories)?
- Should the emulator also support a "dumb" mode (no escape sequences, just
  lines), for showing build logs with colors but no cursor movement?
