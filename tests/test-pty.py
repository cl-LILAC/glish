#!/usr/bin/env python3
"""Real-PTY interactive smoke test for build/glish (Milestone 2)."""

import fcntl
import os
import pty
import select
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

        master, slave = pty.openpty()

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
            # 1. Initial prompt appears with OSC 7 + OSC 133;A + glish>
            boot = pty_in.expect(b"glish>")
            assert b"\x1b]133;A\x1b\\" in boot, "Expected OSC 133;A prompt marker"
            assert b"\x1b]7;file://" in boot, "Expected OSC 7 CWD marker"

            # 2. Kitty Alt+L (CSI 108;3u) inserts λ(, then "+ 20 22)\r"
            os.write(master, b"\x1b[108;3u+ 20 22)\r")
            res1 = pty_in.expect(b"\x1b]133;D;0\x1b\\")
            assert b"42" in res1, f"Expected 42 in output: {res1!r}"
            pty_in.expect(b"\x1b]133;A\x1b\\")
            pty_in.expect(b"glish>")

            # 3. Toggle pure λ> REPL mode with Kitty Alt+M, test multiline auto-continuation
            os.write(master, b"\x1b[109;3u")  # Kitty Alt+M
            pty_in.expect("λ>".encode("utf-8"))
            os.write(master, b"(* 6\r")
            pty_in.expect("│".encode("utf-8"))  # Continuation line rendered!
            os.write(master, b"7)\r")
            res2 = pty_in.expect(b"\x1b]133;D;0\x1b\\")
            assert b"42" in res2, f"Expected 42 from multiline λ> mode: {res2!r}"
            pty_in.expect(b"\x1b]133;A\x1b\\")
            pty_in.expect("λ>".encode("utf-8"))

            # Toggle back to shell mode with Alt+M
            os.write(master, b"\x1b[109;3u")
            pty_in.expect(b"glish>")

            # 4. Real Ctrl-Z suspend + fg resume on foreground process
            os.write(master, b"/bin/sleep 0.4\r")
            pty_in.expect(b"\x1b]133;C\x1b\\")
            time.sleep(0.1)
            os.write(master, b"\x1a")  # Ctrl-Z (SIGTSTP to foreground pgrp)
            stopped = pty_in.expect(b"\x1b]133;D;")
            assert b"Stopped" in stopped, f"Expected Stopped message after Ctrl-Z: {stopped!r}"
            pty_in.expect(b"\x1b]133;A\x1b\\")
            pty_in.expect(b"glish>")

            os.write(master, b"fg %1\r")
            pty_in.expect(b"\x1b]133;D;0\x1b\\")
            pty_in.expect(b"\x1b]133;A\x1b\\")
            pty_in.expect(b"glish>")

            # 5. Background job + kill %1 + wait
            os.write(master, b"/bin/sleep 5 &\r")
            bg_out = pty_in.expect(b"\x1b]133;D;0\x1b\\")
            assert b"[1]" in bg_out, f"Expected [1] bg notice: {bg_out!r}"
            pty_in.expect(b"\x1b]133;A\x1b\\")
            pty_in.expect(b"glish>")

            os.write(master, b"kill -KILL %1 && wait %1; echo BG_CLEAN\r")
            clean = pty_in.expect(b"\x1b]133;D;0\x1b\\")
            assert b"BG_CLEAN" in clean, f"Expected BG_CLEAN: {clean!r}"
            pty_in.expect(b"\x1b]133;A\x1b\\")
            pty_in.expect(b"glish>")

            # 6. Clean EOF exit with Ctrl-D
            os.write(master, b"\x04")
            rc = proc.wait(timeout=5.0)
            assert rc == 0, f"Expected exit code 0 on Ctrl-D, got {rc}"

            # 7. Verify persistent history recorded our commands
            with open(hist_path, "r", encoding="utf-8") as fh:
                hist_text = fh.read()
            assert "λ(+ 20 22)" in hist_text, f"Expected λ(+ 20 22) in history: {hist_text!r}"
            assert "BG_CLEAN" in hist_text, f"Expected BG_CLEAN in history: {hist_text!r}"

            print("PTY interactive smoke test: PASS (OSC 133/7, Kitty Alt+L λ(, Alt+M λ> multiline, Ctrl-Z/fg, bg/kill/wait, Ctrl-D, history)")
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
