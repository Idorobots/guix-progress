#!/usr/bin/env python3
"""Exercise the stock daemon, CLI contract, and real terminal lifecycle.

Run with `python3 tests/integration.py`.  Requires Guix and a reachable daemon.
Only the tiny test packages are built; a fresh version avoids cache-dependent tests.
"""

import errno
import fcntl
import os
from pathlib import Path
import pty
import select
import shutil
import signal
import struct
import subprocess
import tempfile
import termios
import time
import unittest
import uuid


ROOT = Path(__file__).resolve().parents[1]
GUIX = os.environ.get("GUIX", "guix")


@unittest.skipUnless(shutil.which(GUIX), "Guix is required")
class Integration(unittest.TestCase):
    def cleanup_process(self, process):
        if process.poll() is None:
            process.terminate()
            try:
                process.wait(timeout=10)
            except subprocess.TimeoutExpired:
                process.kill()
                process.wait(timeout=10)
        if process.stdout:
            process.stdout.close()

    @classmethod
    def setUpClass(cls):
        cls.temporary = tempfile.TemporaryDirectory(prefix="guix-progress-integration-")
        cls.state = Path(cls.temporary.name) / "sessions"
        cls.env = os.environ.copy()
        cls.env.update(
            GUILE_LOAD_PATH=str(ROOT / "modules") + ":" + cls.env.get("GUILE_LOAD_PATH", ""),
            GUIX_EXTENSIONS_PATH=(str(ROOT / "modules/guix/extensions") + ":" +
                                  str(ROOT / "tests/fixtures/guix/extensions")),
            GUIX_PROGRESS_STATE_DIRECTORY=str(cls.state),
            GUIX_PROGRESS_TEST_NONCE=uuid.uuid4().hex[:12],
            GUIX_PROGRESS_TEST_GUIX=shutil.which(GUIX),
            TERM="xterm-256color",
        )
        cls.env.pop("GUIX_PROGRESS_SESSION", None)
        compiled = str(Path(cls.temporary.name) / "compiled")
        subprocess.run(
            [GUIX, "repl", "-L", "modules", "tests/compile.scm", compiled],
            cwd=ROOT, env=cls.env, capture_output=True, text=True, timeout=120, check=True,
        )
        cls.env["GUILE_LOAD_COMPILED_PATH"] = compiled + ":" + cls.env.get("GUILE_LOAD_COMPILED_PATH", "")

    @classmethod
    def tearDownClass(cls):
        cls.temporary.cleanup()

    def run_guix(self, *args, env=None, success=True):
        result = subprocess.run(
            [GUIX, *args], cwd=ROOT, env=env or self.env,
            text=True, capture_output=True, timeout=120,
        )
        if success:
            self.assertEqual(result.returncode, 0, result.stderr[-5000:])
        return result

    def latest(self):
        snapshots = list(self.state.glob("*/snapshot.scm"))
        self.assertTrue(snapshots, "no session snapshot was published")
        return max(snapshots, key=lambda path: path.stat().st_mtime_ns)

    def wait_for(self, predicate, timeout=30):
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            result = predicate()
            if result:
                return result
            time.sleep(0.05)
        self.fail("timed out waiting for live state")

    def open_tui(self, columns=130, rows=30):
        master, slave = pty.openpty()
        fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", rows, columns, 0, 0))
        original = termios.tcgetattr(slave)
        process = subprocess.Popen(
            [GUIX, "progress"], cwd=ROOT, env=self.env,
            stdin=slave, stdout=slave, stderr=slave, start_new_session=True,
        )
        self.addCleanup(self.cleanup_process, process)
        self.addCleanup(os.close, master)
        self.addCleanup(os.close, slave)
        return process, master, slave, original

    def read_until(self, process, master, needle, timeout=15):
        output = bytearray()
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            if select.select([master], [], [], 0.1)[0]:
                try:
                    chunk = os.read(master, 65536)
                except OSError as error:
                    if error.errno == errno.EIO:
                        break
                    raise
                output.extend(chunk)
                if needle in output:
                    return bytes(output)
            if process.poll() is not None:
                break
        self.fail(f"TUI did not produce {needle!r}: {bytes(output)[-5000:]!r}")

    def wait_tui(self, process, master):
        # A real terminal continuously consumes output, including redraws queued
        # by a burst of test keys.  Do that here instead of filling the PTY.
        deadline = time.monotonic() + 10
        while process.poll() is None and time.monotonic() < deadline:
            if select.select([master], [], [], 0.1)[0]:
                try:
                    os.read(master, 65536)
                except OSError as error:
                    if error.errno != errno.EIO:
                        raise
        process.wait(timeout=1)

    def test_01_live_tree_and_tui(self):
        with tempfile.TemporaryFile() as diagnostics:
            build = subprocess.Popen(
                [GUIX, "progress", "--record-only", "--", "build", "--no-grafts",
                 "--max-jobs=2", "-f", "tests/fixtures/tree.scm"],
                cwd=ROOT, env=self.env, stdout=subprocess.PIPE, stderr=diagnostics,
            )
            self.addCleanup(self.cleanup_process, build)

            def running():
                for path in self.state.glob("*/snapshot.scm"):
                    if "(state . building)" in path.read_text():
                        return path
                return None

            snapshot = self.wait_for(running)
            viewer, master, slave, original = self.open_tui()
            screen = self.read_until(viewer, master, b"progress-test-root")
            self.assertIn(b"\x1b[?1049h", screen)
            self.assertIn(b"\x1b[30;42m", screen)  # Selected row.
            self.assertIn(b"4 known", screen)

            os.write(master, b"/progress-test-left\r")
            self.read_until(viewer, master, b"progress-test-left")
            os.write(master, b"\x1b[D\x1b[Ctsajk\r")
            fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 8, 40, 0, 0))
            self.read_until(viewer, master, b"Resize the terminal")
            fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 30, 130, 0, 0))
            self.read_until(viewer, master, b"GUIX PROGRESS")
            os.write(master, b"q")
            self.wait_tui(viewer, master)
            self.assertEqual(viewer.returncode, 0)
            self.assertEqual(termios.tcgetattr(slave), original)

            stdout, _ = build.communicate(timeout=90)
            diagnostics.seek(0)
            self.assertEqual(build.returncode, 0, diagnostics.read().decode()[-5000:])
            self.assertTrue(stdout.strip().startswith(b"/gnu/store/"))
            self.assertEqual(len(stdout.splitlines()), 1, stdout)
            data = snapshot.read_text()
            self.assertIn("(status . succeeded)", data)
            self.assertEqual(data.count("(state . succeeded)"), 4)
            self.assertNotIn("(state . pending)", data)
            self.assertIn("(phase . generate)", data)
            journal = snapshot.with_name("events.scm").read_text()
            self.assertEqual(journal.count(" build-started "), 4)
            self.assertEqual(journal.count(" build-succeeded "), 4)
            plain = self.run_guix("progress", "--once").stdout
            self.assertIn("4 succeeded", plain)
            self.assertIn("[shared]", plain)
            self.assertIn("`- progress-test-shared", plain)
            self.assertNotIn("\x1b", plain)

    def test_02_tui_signal_restores_terminal(self):
        viewer, master, slave, original = self.open_tui()
        self.read_until(viewer, master, b"GUIX PROGRESS")
        viewer.send_signal(signal.SIGINT)
        self.wait_tui(viewer, master)
        self.assertEqual(viewer.returncode, 0)
        self.assertEqual(termios.tcgetattr(slave), original)

    def test_03_dry_run_does_not_build(self):
        env = self.env | {"GUIX_PROGRESS_TEST_NONCE": uuid.uuid4().hex[:12]}
        self.run_guix("progress", "--record-only", "--", "build", "--dry-run",
                      "--no-substitutes", "--no-grafts", "-f", "tests/fixtures/tree.scm", env=env)
        snapshot = self.latest()
        self.assertIn("(status . dry-run)", snapshot.read_text())
        self.assertNotIn(" build-started ", snapshot.with_name("events.scm").read_text())
        self.assertIn("4 known", self.run_guix("progress", "--once").stdout)

    def test_04_failure_is_recorded_and_propagated(self):
        env = self.env | {"GUIX_PROGRESS_TEST_NONCE": uuid.uuid4().hex[:12],
                          "GUIX_PROGRESS_TEST_FAIL": "1"}
        result = self.run_guix("progress", "--record-only", "--", "build",
                               "--no-grafts", "-f", "tests/fixtures/tree.scm",
                               env=env, success=False)
        self.assertEqual(result.returncode, 1, result.stderr)
        data = self.latest().read_text()
        self.assertIn("(status . failed)", data)
        self.assertIn("(exit-code . 1)", data)
        self.assertIn("(state . failed)", data)
        self.assertIn("(state . blocked)", data)

    def test_05_stdout_and_no_build_command(self):
        expected = self.run_guix("describe", "--format=channels")
        actual = self.run_guix("progress", "--record-only", "--", "describe", "--format=channels")
        self.assertEqual(actual.stdout, expected.stdout)
        self.assertIn("(status . succeeded)", self.latest().read_text())

    def test_06_empty_and_corrupt_state(self):
        empty = Path(self.temporary.name) / "empty"
        corrupt = empty / "broken"
        corrupt.mkdir(parents=True)
        (corrupt / "snapshot.scm").write_text("(incomplete")
        env = self.env | {"GUIX_PROGRESS_STATE_DIRECTORY": str(empty)}
        result = self.run_guix("progress", env=env)
        self.assertIn("No recorded sessions", result.stdout)
        self.assertIn("guix progress -- build", result.stdout)

    def test_07_exec_handoff_resumes_the_same_session(self):
        before = set(self.state.glob("*/snapshot.scm"))
        result = self.run_guix("progress", "--record-only", "--", "progress-exec-test")
        created = set(self.state.glob("*/snapshot.scm")) - before
        self.assertEqual(len(created), 1)
        snapshot = created.pop()
        self.assertIn("(status . succeeded)", snapshot.read_text())
        journal = snapshot.with_name("events.scm").read_text()
        self.assertEqual(journal.count(" session-started "), 1)
        self.assertEqual(journal.count(" session-finished "), 1)
        self.assertIn(" exec ", journal)
        self.assertIn("(channel", result.stdout)
        self.assertNotIn("progress: session", result.stderr)

    def test_08_shell_handoff_keeps_the_program_exit_status(self):
        result = self.run_guix("progress", "--record-only", "--", "shell", "--pure",
                               "hello", "--", "/bin/false", success=False)
        self.assertEqual(result.returncode, 1, result.stderr)
        # shell waits for its child, so the wrapper can retain the final status.
        self.assertIn("(status . failed)", self.latest().read_text())
        self.assertIn("(exit-code . 1)", self.latest().read_text())

    def test_09_interrupt_is_recorded(self):
        env = self.env | {"GUIX_PROGRESS_TEST_NONCE": uuid.uuid4().hex[:12]}
        with tempfile.TemporaryFile() as output:
            process = subprocess.Popen(
                [GUIX, "progress", "--record-only", "--", "build", "--no-grafts",
                 "-f", "tests/fixtures/tree.scm"], cwd=ROOT, env=env,
                stdout=output, stderr=output,
            )
            self.addCleanup(self.cleanup_process, process)
            self.wait_for(lambda: self.latest() if "(state . building)" in self.latest().read_text() else None)
            snapshot = self.latest()
            process.send_signal(signal.SIGTERM)
            process.wait(timeout=15)
            self.assertEqual(process.returncode, -signal.SIGTERM)
            self.assertIn("(status . interrupted)", snapshot.read_text())
            self.assertIn("(exit-code . 143)", snapshot.read_text())

    def test_10_inherited_session_does_not_overwrite_its_parent(self):
        parent = self.latest()
        original = parent.read_text()
        before = set(self.state.glob("*/snapshot.scm"))
        env = self.env | {"GUIX_PROGRESS_SESSION": str(parent.parent)}
        self.run_guix("progress", "--record-only", "--", "describe", env=env)
        self.assertEqual(len(set(self.state.glob("*/snapshot.scm")) - before), 1)
        self.assertEqual(parent.read_text(), original)

    def test_11_suspend_and_resume_restore_terminal(self):
        viewer, master, slave, original = self.open_tui()
        self.read_until(viewer, master, b"GUIX PROGRESS")
        viewer.send_signal(signal.SIGTSTP)
        self.wait_for(lambda: os.waitpid(viewer.pid, os.WUNTRACED | os.WNOHANG)[1])
        self.assertEqual(termios.tcgetattr(slave), original)
        viewer.send_signal(signal.SIGCONT)
        self.read_until(viewer, master, b"GUIX PROGRESS")
        os.write(master, b"q")
        self.wait_tui(viewer, master)
        self.assertEqual(viewer.returncode, 0)
        self.assertEqual(termios.tcgetattr(slave), original)

    def test_12_direct_store_api_and_later_batches_from_a_script(self):
        result = self.run_guix("progress", "--record-only", "--", "repl",
                               "tests/fixtures/direct.scm")
        self.assertTrue(result.stdout.strip().startswith("/gnu/store/"))
        data = self.latest().read_text()
        self.assertIn("(status . succeeded)", data)
        self.assertEqual(data.count("(state . succeeded)"), 3)
        self.assertEqual(self.latest().with_name("events.scm").read_text().count(" plan "), 2)


if __name__ == "__main__":
    unittest.main(verbosity=2)
