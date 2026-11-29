# fterm

A terminal emulator library for Fortran programs:

- a **pseudo-terminal** (`fterm_pty`) to run a shell or another interactive program;
- an **xterm-compatible emulator** (`fterm_vt`, `fterm_screen`) that turns the
  program's output into a screen of character cells;
- **`QtfTerminal`** (`fterm_widget`), a Qt widget that shows the screen and sends
  the user's keys back, built on [qt-fortran](https://github.com/jacobwilliams/qt-fortran).

See [PLAN.md](PLAN.md) for the design.

## Build, test, run

```sh
pixi run build      # the library (and qt-fortran)
pixi run test       # the tests (headless: QT_QPA_PLATFORM=offscreen)
pixi run example    # a terminal window running your shell (optimized build)
```

The tasks run qt-fortran's `tools/fpm_qt.py`, which supplies the C++ and Qt
settings fpm needs. To run another program in the example, name it after the task:

```sh
pixi run example htop       # htop is in the pixi environment on osx-arm64
pixi run example vim README.md
```

## Use

```fortran
use fterm
type(QtfTerminal) :: term

term = QtfTerminal(parent)
call term%start('/bin/zsh', [character(len=2) :: '-l'], cwd=project_dir)
call term%sendText('fpm run'//achar(13))
call term%titleChanged%connect(on_title, state)
call term%finished%connect(on_exit, state)        ! exit code
call term%setColors(palette, foreground=fg, background=bg)
call term%setScrollbackLines(10000)
```

It also has `feed` (show output without a program), `copy`, `paste`,
`selectAll`, `selectedText`, `clear`, `scrollToBottom`, `isRunning`,
`exitStatus`, `terminate`, `setTerminalFont`, `rows`, `cols`, `screenText`,
`title` and a `bell` signal.

The emulator and the pseudo-terminal don't use Qt: `screen_t` and `session_t`
work without a GUI.

The only C is `fterm_pty_c.c`: the platform calls (`forkpty`, `ioctl`,
`waitpid`, ConPTY) that standard Fortran cannot make.
