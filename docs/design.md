# glish — Architecture & Design Specification

## 1. Mission & Non-Goals

`glish` (*Generix LIsp SHell*) is a standalone interactive Common Lisp shell for Linux and LILAC (`lilac-os` / `generix` / `side2d`).

### Non-Goals (Explicitly Out of Scope)
- **Not a `/bin/sh` or `/bin/bash` replacement:** Keep system `dash`/`bash` for foreign scripts, `pacman` hooks, `Makefile`s, and `#!/bin/bash` (LILAC Pillar 4).
- **Not a 100% GNU Bash bug-for-bug clone:** No `shopt` matrices, namerefs, `extglob`, or legacy `IFS` quirks. Legacy environment scripts use `bash-source`.
- **Not a shared multi-tab daemon (`glishd`):** Each interactive shell is its own SBCL process (pre-dumped core with COW-shared read-only pages) so POSIX job control, `chdir`, umask, crash isolation, and `side2d hold` survival stay simple and exact.
- **Not a custom VT100/xterm emulator:** Run inside real PTYs (`side2d`/Ghostty VT, `foot`, SSH, `ttyS0`) paired with an optional s-expression sidecar socket.

---

## 2. Lexical & Syntactic Boundary (Quasiquote Model)

To avoid heuristic parser ambiguity (the Xonsh trap), `glish` uses a single unambiguous rule:

| Syntax | Meaning |
|---|---|
| `(cmd1 && cmd2)` | Bash-style subshell (cloned shell state) |
| `,(expr)` or `λ(expr)` | Evaluate Common Lisp form `expr` (statement or inline single value) |
| `,@(expr)` or `λ@(expr)` | Evaluate Common Lisp form `expr` and splice sequence elements as separate `argv` entries |
| `$(cmd)` | Shell command substitution (stdout with trailing newlines stripped) |
| `foo,bar`, `-Wl,-rpath,/lib`, `${x,,}` | Ordinary shell text (comma triggers Lisp **only** when immediately followed by `(` or `@(`) |

Inside `,(...)` / `λ(...)`, balanced Common Lisp S-expression scanning respects Lisp strings (`"..."`), escapes (`\`), character literals (`#\(`), bar-quoted symbols (`|...|`), line comments (`;...`), and block comments (`#|...|#`).

Lisp source is stored on AST nodes as balanced source text and read/evaluated in the `glish-user` package (using `:cl` and `:glish`) at evaluation time, so statements that load systems or define macros work cleanly in subsequent statements.

---

## 3. Hybrid Byte / CLOS Pipeline Protocol

Every pipeline `stage1 | stage2 | ... | stageN` inspects stage kinds:
- **External → External:** Connected directly with OS `pipe2(O_CLOEXEC)` file descriptors via `glish.posix:spawn-process`. Zero Lisp heap traffic.
- **Lisp → Lisp:** Stage `k` evaluates to a Lisp object (or sequence of objects) passed directly as `*pipe-input*` (or bound stream/value) to stage `k+1`.
- **Lisp → External:** Stage `k`'s value is serialized via generic function `write-for-pipe (object stream)` into the OS pipe feeding stage `k+1`.
- **External → Lisp:** Stage `k`'s stdout pipe is exposed to stage `k+1` as `*pipe-input*` (a readable stream / lazy line source, with helpers like `(lines)`, `(slurp)`, `(sexps)`).

---

## 4. C11 POSIX Shim (`c/glish_spawn.c` -> `build/libglish_spawn.so`)

SBCL must never call raw `fork()` when background threads may exist. All process launching and low-level TTY/signal plumbing lives in one tiny, auditable C11 shared library (`-std=c11 -O2 -Wall -Wextra -Werror`):
- `posix_spawn` / `posix_spawnp` with `posix_spawn_file_actions_addchdir_np`, `adddup2`, `addopen`, `addclose`, `POSIX_SPAWN_SETPGROUP`, `POSIX_SPAWN_SETSIGDEF`, `POSIX_SPAWN_SETSIGMASK`.
- `waitpid` decoding into `{pid, kind, code}`.
- `pipe2(..., O_CLOEXEC)`, `open`, `close`, `dup`, `dup2`, `read`, `write`.
- Process group / TTY helpers (`getpgrp`, `setpgid`, `tcgetpgrp`, `tcsetpgrp`, `isatty`, `TIOCGWINSZ`, raw `termios` enter/leave).
- Async-signal-safe self-pipe for `SIGCHLD`, `SIGWINCH`, `SIGINT`, `SIGTSTP`, `SIGTERM`.

---

## 5. Module Layout & Milestones

```text
c/glish_spawn.h, c/glish_spawn.c  -> build/libglish_spawn.so
lisp/
  package.lisp       — Package contracts (glish.posix, glish.ast, glish.parser, glish.env, glish.eval, glish.builtins, glish, glish-user)
  posix-shim.lisp    — sb-alien bindings to libglish_spawn.so
  ast.lisp           — AST classes & parse conditions (glish-parse-error, incomplete-input-error)
  lexer.lisp         — Tokenizer with quasiquote ,(/λ( and heredoc support
  parser.lisp        — Recursive-descent POSIX/Bash 80/20 + Lisp statement parser
  env.lisp           — Shell state, scoping, aliases, functions, subshell cloning
  builtins.lisp      — Builtins (cd, export, test, bash-source, ...) + Lisp pipeline helpers
  eval.lisp          — Expansion, globbing, redirections, hybrid byte/CLOS pipelines, control flow
  main.lisp          — CLI (-c, script file, basic REPL) & standalone core entrypoint
```

### Roadmap
- **Milestone 0:** Repo scaffold, C11 `libglish_spawn.so`, SBCL FFI, minimal runner & tests.
- **Milestone 1:** 80/20 POSIX/Bash parser + evaluator + quasiquote `,(`/`λ(` + hybrid pipelines + `bash-source` + Bash parity tests.
- **Milestone 2:** Interactive job control (`Ctrl-Z`/`fg`/`bg`), pure-CL multi-line editor (Vi/Emacs, Kitty keys, `Alt+L` -> `λ(`, toggleable `λ>` mode, highlighting, completion, shared history), pre-dumped core.
- **Milestone 3:** Native OSC 133/7/7501 + OSC 7502 Presentations + `$XDG_RUNTIME_DIR/glish/<pid>.sock` sidecar protocol + `glish/side2` plug-in.
- **Milestone 4:** `glish/lilac-os` plug-in (`lilac-init` / `lilac-hostd` / `lilac-logd`) & `lilac-os` `mkosi` image integration.
