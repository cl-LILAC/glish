#!/usr/bin/env python3
"""Real-PTY interactive smoke test for build/glish (Milestone 2)."""

import fcntl
import os
import pty
import select
import struct
import subprocess
import tempfile
import termios
import time


class PtyReader:
    def __init__(self, fd):
        self.fd = fd
        self.buf = bytearray()

    def expect(self, needle, timeout=5.0):
        deadline = time.monotonic() + timeout
        while True:
            idx = self.buf.find(needle)
            if idx != -1:
                end = idx + len(needle)
                consumed = bytes(self.buf[:end])
                del self.buf[:end]
                return consumed
            if time.monotonic() >= deadline:
                raise AssertionError(
                    f"Timed out waiting for {needle!r}; buffer:\n{self.buf.decode('utf-8', 'replace')!r}"
                )
            r, _, _ = select.select([self.fd], [], [], 0.05)
            if r:
                try:
                    chunk = os.read(self.fd, 4096)
                except OSError:
                    chunk = b""
                if not chunk:
                    raise AssertionError(
                        f"EOF waiting for {needle!r}; buffer:\n{self.buf.decode('utf-8', 'replace')!r}"
                    )
                self.buf.extend(chunk)


def test_completions(fd, reader):
    def frame(keys, panel=True):
        os.write(fd, keys)
        output = reader.expect(b"\x1b[?25h")
        if panel:
            assert b"\x1b7" in output and b"\x1b8" in output, output
        else:
            assert b"\x1b[J" in output and b"\x1b7" not in output, output
        return output

    def submit(keys):
        os.write(fd, keys + b"\r")
        reader.expect(b"\x1b]133;C\x1b\\")
        output = reader.expect(b"\x1b]133;D;0\x1b\\")
        reader.expect(b"\x1b]133;A\x1b\\")
        reader.expect(b"\x1b[?25h")
        return output

    # The two commands and their docs come from this PTY's init.lisp.
    reader.expect(b"\x1b[?25h")
    first = frame(b"pty-demo-\t")
    assert b"1/2" in first and b"\x1b[1;7m" in first and b"defcmd" in first, first
    assert b"Alpha documentation" in first and b"--verbose" in first, first
    second = frame(b"\x1b[B")
    assert b"2/2" in second and b"Beta documentation" in second, second
    assert b"\x1b[J" not in second and b"\x1b[K" in second, second
    for key, count in [(b"\x1b[A", b"1/2"), (b"\x1b[D", b"2/2"),
                       (b"\x1b[C", b"1/2"), (b"\x1b[Z", b"2/2"),
                       (b"\t", b"1/2")]:
        assert count in frame(key)
    accepted = frame(b"\r", panel=False)
    assert b"pty-demo-alpha" in accepted and b"\x1b]133;C" not in accepted, accepted
    flag = frame(b"--v\t")
    assert b"Print extra output" in flag and b"--[no-]verbose" in flag, flag
    frame(b"\r", panel=False)
    assert b"VERBOSE_OK" in submit(b"")

    # Discover an optional package in shell position, then complete its
    # exported operation and execute the resulting Lisp form.
    package = frame(b"generix.pty\t")
    assert b"GENERIX.PTY" in package and b"generix" in package, package
    frame(b"\r", panel=False)
    function = frame(b"squ\t")
    assert b"Square a number" in function and b"square number)" in function, function
    frame(b"\r", panel=False)
    assert b"144" in submit(b" 12)")

    # A resize must replace the old layout while leaving the typed text intact.
    lisp = frame(b",(mapca\t")
    assert b"COMMON-LISP" in lisp and b"mapcan function" in lisp, lisp
    assert b"mapcar function" in frame(b"\x1b[B")
    fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", 7, 36, 0, 0))
    resized = reader.expect(b"\x1b[?25h")
    assert b"\x1b[J" in resized and b"mapcar" in resized and resized.count(b"\n") <= 6, resized
    cancelled = frame(b"\x1b", panel=False)
    assert b"mapca" in cancelled and b"mapcar" not in cancelled, cancelled
    assert b"1\r\n2\r\n3" in submit(b"r #'1+ '(0 1 2))")

    frame(b"pty-demo-\t")
    frame(b"\x07", panel=False)
    assert b"BETA_OK" in submit(b"beta")
    fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", 24, 104, 0, 0))
    reader.expect(b"\x1b[?25h")


def test_plain_input(glish_bin, env, tmp):
    piped = subprocess.run([glish_bin, "-i"], input=b"echo PIPE_OK\n", env=env, cwd=tmp,
                           capture_output=True, timeout=5, check=True)
    assert piped.stdout == b"PIPE_OK\n", piped
    master, slave = pty.openpty()
    try:
        with subprocess.Popen([glish_bin], stdin=slave, stdout=slave, stderr=slave,
                              env=dict(env, TERM="dumb"), cwd=tmp) as proc:
            try:
                reader = PtyReader(master)
                assert b"\x1b" not in reader.expect(b"glish> ")
                os.write(master, b"echo\tDUMB_OK\r")
                result = reader.expect(b"glish> ")
                assert b"\x1b" not in result and b"\nDUMB_OK" in result, result
                os.write(master, b"\x04")
                assert proc.wait(timeout=5) == 0
            finally:
                if proc.poll() is None:
                    proc.kill()
    finally:
        os.close(master)
        os.close(slave)


def main():
    repo = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
    glish_bin = os.path.join(repo, "build", "glish")
    assert os.path.exists(glish_bin), f"Missing {glish_bin}; run make build-image first"

    with tempfile.TemporaryDirectory(prefix="glish-pty-") as tmp:
        hist_path = os.path.join(tmp, "history.sexp")
        env = os.environ.copy()
        env["HOME"] = tmp
        env["GLISH_HISTORY_FILE"] = hist_path
        env["TERM"] = "xterm-256color"

        env["XDG_CONFIG_HOME"] = tmp
        os.mkdir(os.path.join(tmp, "glish"))
        with open(os.path.join(tmp, "glish", "init.lisp"), "w", encoding="utf-8") as init:
            init.write("""
(defcmd pty-demo-alpha (&key (verbose nil :flag t :doc "Print extra output"))
  "Alpha documentation"
  (write-line (if verbose "VERBOSE_OK" "ALPHA_OK"))
  (values 0 nil))
(defcmd pty-demo-beta ()
  "Beta documentation"
  (write-line "BETA_OK")
  (values 0 nil))
(defpackage #:generix.pty (:use #:cl) (:export #:square))
(in-package #:generix.pty)
(defun square (number)
  "Square a number."
  (* number number))
""")
        test_plain_input(glish_bin, env, tmp)
        master, slave = pty.openpty()
        fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 24, 104, 0, 0))

        def attach_ctty():
            os.setsid()
            fcntl.ioctl(slave, termios.TIOCSCTTY, 0)

        proc = subprocess.Popen(
            [glish_bin],
            stdin=slave,
            stdout=slave,
            stderr=slave,
            env=env,
            cwd=tmp,
            close_fds=True,
            preexec_fn=attach_ctty,
        )
        os.close(slave)
        pty_in = PtyReader(master)

        try:
            # 1. Initial prompt appears with OSC 7 + OSC 133;A + Generix CADR Mono => ligature
            boot = pty_in.expect(b"=>")
            assert b"\x1b]133;A\x1b\\" in boot, "Expected OSC 133;A prompt marker"
            assert b"\x1b]7;file://" in boot, "Expected OSC 7 CWD marker"

            test_completions(master, pty_in)

            # 2. Kitty Alt+L (CSI 108;3u) inserts λ(, then "+ 20 22)\r"
            os.write(master, b"\x1b[108;3u+ 20 22)\r")
            res1 = pty_in.expect(b"\x1b]133;D;0\x1b\\")
            assert b"42" in res1, f"Expected 42 in output: {res1!r}"
            pty_in.expect(b"\x1b]133;A\x1b\\")
            pty_in.expect(b"=>")

            # 3. Toggle pure λ=> REPL mode with Kitty Alt+M, test multiline auto-continuation
            os.write(master, b"\x1b[109;3u")  # Kitty Alt+M
            pty_in.expect("λ=>".encode("utf-8"))
            os.write(master, b"(* 6\r")
            pty_in.expect("│".encode("utf-8"))  # Continuation line rendered!
            os.write(master, b"7)\r")
            res2 = pty_in.expect(b"\x1b]133;D;0\x1b\\")
            assert b"42" in res2, f"Expected 42 from multiline λ=> mode: {res2!r}"
            pty_in.expect(b"\x1b]133;A\x1b\\")
            pty_in.expect("λ=>".encode("utf-8"))

            # Toggle back to shell mode with Alt+M
            os.write(master, b"\x1b[109;3u")
            pty_in.expect(b"=>")

            # 4. Real Ctrl-Z suspend + fg resume on foreground process
            os.write(master, b"/bin/sleep 0.4\r")
            pty_in.expect(b"\x1b]133;C\x1b\\")
            time.sleep(0.1)
            os.write(master, b"\x1a")  # Ctrl-Z (SIGTSTP to foreground pgrp)
            stopped = pty_in.expect(b"\x1b]133;D;")
            assert b"Stopped" in stopped, f"Expected Stopped message after Ctrl-Z: {stopped!r}"
            pty_in.expect(b"\x1b]133;A\x1b\\")
            pty_in.expect(b"=>")

            os.write(master, b"fg %1\r")
            pty_in.expect(b"\x1b]133;D;0\x1b\\")
            pty_in.expect(b"\x1b]133;A\x1b\\")
            pty_in.expect(b"=>")

            # 5. Background job + kill %1 + wait
            os.write(master, b"/bin/sleep 5 &\r")
            bg_out = pty_in.expect(b"\x1b]133;D;0\x1b\\")
            assert b"[1]" in bg_out, f"Expected [1] bg notice: {bg_out!r}"
            pty_in.expect(b"\x1b]133;A\x1b\\")
            pty_in.expect(b"=>")

            os.write(master, b"kill -KILL %1 && wait %1; echo BG_CLEAN\r")
            clean = pty_in.expect(b"\x1b]133;D;0\x1b\\")
            assert b"BG_CLEAN" in clean, f"Expected BG_CLEAN: {clean!r}"
            pty_in.expect(b"\x1b]133;A\x1b\\")
            pty_in.expect(b"=>")

            # 6. Clean EOF exit with Ctrl-D
            os.write(master, b"\x04")
            rc = proc.wait(timeout=5.0)
            assert rc == 0, f"Expected exit code 0 on Ctrl-D, got {rc}"

            # 7. Verify persistent history recorded our commands
            with open(hist_path, "r", encoding="utf-8") as fh:
                hist_text = fh.read()
            assert "λ(+ 20 22)" in hist_text, f"Expected λ(+ 20 22) in history: {hist_text!r}"
            assert "BG_CLEAN" in hist_text, f"Expected BG_CLEAN in history: {hist_text!r}"

            print("PTY interactive smoke test: PASS (completion, plain input, OSC 133/7, Kitty Alt+L λ(, Alt+M λ> multiline, Ctrl-Z/fg, bg/kill/wait, Ctrl-D, history)")
        finally:
            try:
                os.close(master)
            except OSError:
                pass
            if proc.poll() is None:
                proc.kill()
                proc.wait()


if __name__ == "__main__":
    main()
