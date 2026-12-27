# tui-backend-tty

[`tui-protocol`](https://github.com/egao1980/tui-protocol) backend on the real terminal. Brief: [`cl-stack/docs/capabilities/tui.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/tui.md) ([#274](https://github.com/egao1980/cl-stack/issues/274)).

**Status: implemented** (Unix: termios raw mode + SIGWINCH via CFFI into libc; Windows: console VT mode via kernel32). The pty tests pass on macOS arm64 (0.1.2), and on Linux x86-64 and Windows (0.2.0).

```lisp
(asdf:load-system "tui-backend-tty")

(if (tui-backend-tty:tty-available-p)
    (stack-tui:run-tui (make-instance 'my-app) :backend (tui-backend-tty:make-tty-backend))
    …)   ; stdin/stdout not a terminal: use tui-backend-terminal, or fail
```

| OS | How |
|----|-----|
| Linux, macOS | CFFI into libc: `isatty`, `tcgetattr` / `cfmakeraw` / `tcsetattr` on an opaque termios buffer, `ioctl(TIOCGWINSZ)`, `SIGWINCH` through the implementation's signal API. |
| Windows 10 1809+ | CFFI into kernel32: `GetConsoleMode` / `SetConsoleMode` (VT input, VT processing), UTF-8 code pages, `WaitForMultipleObjects`, `ReadConsoleInputW`, `GetConsoleScreenBufferInfo`. |

No C shim, no overlays, no grovel: the package is source-only.

- `backend-start` saves the terminal state and enters raw mode. It signals `tty-not-a-terminal` (a `tui-backend-error`) when stdin or stdout is not a terminal.
- `backend-stop` restores the saved state exactly. `run-tui` calls it on every exit, including errors. An exit hook restores it when the process exits without unwinding `run-tui`.
- A failed system call signals `tty-system-error` with the operation and errno (Unix, read through CFFI off SBCL) or `GetLastError` (Windows). A write that keeps returning 0 octets is a `tty-system-error` too, not a busy loop.
- A window resize wakes `backend-read`. `run-tui` then sees the new `backend-size` and sends a `resize-message`.

- `tui:backend-wake` ends the running `backend-read`, or the next one: a `tui-send` from another thread is handled at once instead of at the next poll (up to 50 ms). A wake is kept while the backend is stopped, and several count as one. Unix: a pipe next to the input in `select`. Windows: an event next to the console handle.

## The terminal's size without a backend

`(tui-backend-tty:terminal-size &key output)` → `(values cols rows)`, or `NIL` when the output is not a terminal or does not know its size.

```lisp
(w:make-progress items :ncols (lambda () (tui-backend-tty:terminal-size)))
```

## Standard error off the screen

Native libraries and child processes that write to standard error draw over the TUI. Name a file, and they write there while the backend owns the terminal:

```lisp
(tui-backend-tty:make-tty-backend :stderr "/home/me/.cache/my-app/stderr.log")
```

- Off unless you ask for it. The file is appended to. A new file can be opened by its user only (mode 0600; on Windows one access rule, for the owner). An existing file keeps its permissions.
- `backend-stop` puts standard error back, also after an error and from the exit hook. The report of an error that ends the process is written while the TUI still runs, so it is in the file.
- A file that does not open signals `tty-stderr-error` (a `tty-system-error`) before anything is changed. Restart `continue` starts with standard error as it is.
- It is the process's standard error, so all threads share it.
- Unix: `dup2` on fd 2. A screen on fd 2 (`:output 2`) stays on the terminal. Windows: the standard handle, fd 2 of the C runtimes `ucrtbase` and `msvcrt`, and on SBCL the Lisp's own stream. A library with a C runtime linked into it is not reached.

## Tests

The tests start a child Lisp on a pty from [`pty-protocol`](https://github.com/egao1980/pty-protocol) ([`pty-backend-native`](https://github.com/egao1980/pty-backend-native)) and read the terminal state with `stty` (Unix) or `GetConsoleMode` (Windows). The tests that need `sh` or a screen on fd 2 are skipped on Windows. The write loop is tested through a stub writer, without a terminal.

## License

MIT
