<p align="center">
  <img src="media/logo.svg" width="128" height="128" alt="fterm logo: a prompt chevron and the Fortran F in a terminal window">
</p>

**fterm** — A terminal emulator library for Fortran programs:

- a **pseudo-terminal** (`fterm_pty`) to run a shell or another interactive program;
- an **xterm-compatible emulator** (`fterm_vt`, `fterm_screen`) that turns the
  program's output into a screen of character cells;
- **`QtfTerminal`** (`fterm_widget`), a Qt widget that shows the screen and sends
  the user's keys back, built on [qt-fortran](https://github.com/jacobwilliams/qt-fortran).

![A macOS window running zsh in QtfTerminal: ls lists the fterm repository in color](media/screenshot.png)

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

See [PLAN.md](PLAN.md) for the design.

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
`selectAll`, `selectedText`, `clear`, `scrollToBottom`, `isRunning`, `isBusy`,
`exitStatus`, `terminate`, `setTerminalFont`, `rows`, `cols`, `screenText`,
`title` and a `bell` signal.

The emulator and the pseudo-terminal don't use Qt: `screen_t` and `session_t`
work without a GUI.

## Platforms

The pseudo-terminal (`src/fterm_pty.F90`) calls the operating system directly
from Fortran: `forkpty`, `execvp`, `waitpid` and friends on Linux and macOS,
ConPTY on Windows 10 1809+. The only C is `src/fterm_pty_c.c`, three one-line
wrappers: `ioctl` and `fcntl` are variadic, which Fortran cannot call (on Apple
Silicon a fixed-argument declaration silently passes garbage), and `errno` is
a macro.

Fortran cannot read C headers, so the constants these calls need (such as
`TIOCSWINSZ`, `O_NONBLOCK`, `EAGAIN`) are written out in `fterm_pty.F90`, with a
table of their values on each platform. They are part of each system's binary
interface and do not change, but they differ between systems: Linux on x86_64
and aarch64 and macOS are covered. **Porting to another system or CPU (the
BSDs, Linux on PowerPC or MIPS, ...) means checking these values against its
headers** and running `test_pty`, which checks the size a program sees and
non-blocking reads.

fpm selects the platform code with a preprocessor macro (`FTERM_LINUX`,
`FTERM_MACOS`, `FTERM_WINDOWS`) defined by the `os` feature in `fpm.toml`.

The Windows code compiles, but has not been run yet.
