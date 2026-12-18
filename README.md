# glish — Generix LIsp SHell

> Part of the **[LILAC](https://github.com/cl-LILAC)** (*Lisp-Integrated Linux Architecture & Core*) ecosystem alongside [lilac-init](https://github.com/cl-LILAC/lilac-init), [lilac-os](https://github.com/cl-LILAC/lilac-os), and [generix](https://github.com/cl-LILAC/generix).

`glish` is an interactive, POSIX/Bash-ergonomic **Common Lisp shell** built on SBCL with a minimal C11 `posix_spawn` shim (`libglish_spawn.so`). It runs standalone on any Linux distribution today and is designed to plug cleanly into **`side2d`**, **`generix`**, and **`lilac-os`**.

## Core Ideas

1. **80/20 Bash Ergonomics + `bash-source` Escape Hatch**
   - Familiar interactive and agent-friendly shell syntax (`|`, `&&`, `||`, redirections, heredocs, quoting, globbing, parameter expansion, `$(...)`, control flow, job control).
   - Leaves `/bin/sh` and `/bin/bash` untouched for system/foreign scripts (LILAC Pillar 4).
   - `bash-source <script>` runs legacy bash files (e.g. `venv/bin/activate`) in real `bash` and imports the `env` + `cwd` delta.
2. **Quasiquote Lisp Surface: `,(` / `λ(` and `,@(` / `λ@(`**
   - Shell lines act like a Common Lisp quasiquote template:
     - `,(+ 1 2)` or `λ(+ 1 2)` evaluates a Lisp form (at statement position or inline in an argument).
     - `ls ,@(files "*.lisp")` or `ls λ@(files "*.lisp")` splices a Lisp list directly into `argv` without word-splitting footguns.
   - `(cd build && make)` stays 100% Bash-compatible subshell syntax; ordinary commas (`mount -o rw,noatime`, `gcc -Wl,-rpath,/lib`) never collide.
3. **Hybrid Byte / CLOS Pipelines**
   - External → External stages use zero-copy OS `pipe(2)` file descriptors.
   - Lisp → Lisp stages pass live Common Lisp / CLOS objects with zero text serialization.
   - Mixed stages coerce cleanly via `glish:write-for-pipe` / stream readers.
4. **Never `fork()` SBCL**
   - A tiny C11 shared shim (`c/glish_spawn.c`) handles `posix_spawn`, process groups, FD actions, `termios`, and an async-signal-safe self-pipe so SBCL stays safe even with background threads.

## Explore with Tab

Press **Tab** to browse matches and read the selected item's usage, documentation
and source. Try `bash-sour`, `echo $HO`, or `,(mapca`. The same Lisp completion
works in `λ(`, splice forms and the **Alt+M** REPL.

| Key | While browsing |
| --- | --- |
| Tab, Down, Right | Next match |
| Shift+Tab, Up, Left | Previous match |
| Enter | Insert the selection. Press Enter again to run the line. |
| Esc, Ctrl-G | Close the panel and keep the original input |

Typing closes the panel and continues editing. Even a single match waits for
Enter so you can read its help. Glish uses plain line input on `TERM=dumb`
and when input or output is redirected.

* **Shell commands.** A `defcmd` contributes its docstring, argument syntax,
  flags, and declared `:choices`. Use choices on the first positional argument
  for subcommands. Options support both `--mode j` and `--mode=j`.
* **Loaded integrations.** Try `generix.`, `lilac`, or `glish.` at the shell
  prompt. Select a package to insert `,(package:`, then press Tab for exports.
  Inside a Lisp form, you can also search by operation name. Glish supplies
  the package qualifier for matching exports outside `glish-user`.
* **SIDE2.** With the optional `glish/side2` system loaded, try `side2-`,
  `side2-read --`, or `λ(glish.side2:`. Completion inspects the current Lisp
  image without loading plug-ins or opening connections.

For a loaded Generix or LILAC package, Tab also looks up the first argument of
qualified `run-command`, `execute-command`, `invoke-command` and `dispatch-command`
calls in that package's `*commands*`, `*command-registry*`, `*desktop-commands*`
or `*workbench-commands*` hash tables. String and keyword keys are supported.
The panel can display a description string, a function's documentation or
`:doc` / `:description` and `:usage` from a property list.

## Building & Testing

```bash
make test         # Compile libglish_spawn.so and run all Lisp + parity tests
make test-pty     # Exercise the interactive shell in a real pseudo-terminal
make build-image  # Dump standalone compressed SBCL executable to build/glish
./build/glish -c 'echo hello from ,(lisp-implementation-type)'
```

## Documentation

- [docs/design.md](docs/design.md) — Settled architectural decisions, module boundaries, and phased roadmap.
