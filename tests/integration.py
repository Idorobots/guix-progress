#!/usr/bin/env python3
"""Exercise the stock daemon, CLI contract, and real terminal lifecycle.

Run with `python3 tests/integration.py`.  Requires Guix and a reachable daemon.
Only the tiny test packages are built; a fresh version avoids cache-dependent tests.
"""

import errno
import fcntl
import gzip
import os
from pathlib import Path
import pty
import pyte
import re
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


class TerminalScreen(pyte.Screen):
    """Add VT scroll-up/down, which ncurses uses but pyte 0.8 omits."""

    def scroll_up(self, count=1):
        y = self.cursor.y
        self.cursor.y = self.margins.bottom if self.margins else self.lines - 1
        for _ in range(min(count or 1, self.lines)):
            self.index()
        self.cursor.y = y

    def scroll_down(self, count=1):
        y = self.cursor.y
        self.cursor.y = self.margins.top if self.margins else 0
        for _ in range(min(count or 1, self.lines)):
            self.reverse_index()
        self.cursor.y = y


class TerminalStream(pyte.ByteStream):
    csi = dict(pyte.ByteStream.csi, S="scroll_up", T="scroll_down")
    events = pyte.ByteStream.events | {"scroll_up", "scroll_down"}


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
            GUIX_EXTENSIONS_PATH=(str(ROOT / "tests/fixtures") + ":" +
                                  str(ROOT / "modules/guix/extensions") + ":" +
                                  str(ROOT / "tests/fixtures/guix/extensions")),
            GUIX_PROGRESS_TEST_MODULES=str(ROOT / "modules"),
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
        cls.env["GUIX_PROGRESS_TEST_COMPILED"] = compiled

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

    def open_tui(self, columns=130, rows=30, env=None, command=("progress",), guix=None):
        master, slave = pty.openpty()
        fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", rows, columns, 0, 0))
        original = termios.tcgetattr(slave)
        process = subprocess.Popen(
            [guix or GUIX, *command], cwd=ROOT, env=env or self.env,
            stdin=slave, stdout=slave, stderr=slave, start_new_session=True,
        )
        self.addCleanup(self.cleanup_process, process)
        self.addCleanup(os.close, master)
        self.addCleanup(os.close, slave)
        if not hasattr(self, "terminals"):
            self.terminals = {}
        screen = TerminalScreen(columns, rows)
        self.terminals[master] = (screen, TerminalStream(screen))
        return process, master, slave, original

    def terminal_output(self, master, data):
        self.terminals[master][1].feed(data)

    def resize_tui(self, process, master, slave, columns, rows):
        self.terminals[master][0].resize(rows, columns)
        fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", rows, columns, 0, 0))
        # A real controlling TTY delivers this automatically. Our subprocess
        # has a new session but deliberately no controlling terminal.
        process.send_signal(signal.SIGWINCH)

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
                self.terminal_output(master, chunk)
                visible = "\n".join(self.terminals[master][0].display).encode()
                if needle in output or needle in visible:
                    return bytes(output) + b"\n" + visible
            if process.poll() is not None and not select.select([master], [], [], 0)[0]:
                break
        self.fail(f"TUI did not produce {needle!r}: {bytes(output)[-5000:]!r}")

    def read_frame(self, process, master, predicate=lambda lines: True, timeout=15):
        """Check the emulated screen, including ncurses' incremental updates."""
        screen = self.terminals[master][0]
        deadline = time.monotonic() + timeout
        received = False
        while time.monotonic() < deadline:
            if select.select([master], [], [], 0.02)[0]:
                try:
                    data = os.read(master, 65536)
                except OSError as error:
                    if error.errno == errno.EIO:
                        break
                    raise
                self.terminal_output(master, data)
                received = True
                continue
            lines = [line.rstrip() for line in screen.display]
            if received and any("GUIX PROGRESS" in line for line in lines) and predicate(lines):
                return lines
            if process.poll() is not None:
                break
        self.fail(f"TUI did not display the expected screen: {screen.display!r}")

    def recording_env(self, name, dependencies, logs=False):
        directory = Path(self.temporary.name) / name / "session"
        directory.mkdir(parents=True)
        preview = directory / "build-tail.scm"
        if logs:
            preview.write_text('((lines . (' + ' '.join(f'"log-{i:02}"' for i in range(10)) + ')))')
        nodes = []
        for node, deps in dependencies.items():
            dep_text = " ".join(f'"{dep}"' for dep in deps)
            nodes.append(
                f'((id . "{node}") (name . "{node}") (kind . build) (state . cancelled) '
                f'(started . 100) (deps . ({dep_text})) (outputs . ("/output/{node}"))'
                + (f' (log-tail . "{preview}")' if logs else '') + ')'
            )
        children = {dep for deps in dependencies.values() for dep in deps}
        roots = " ".join(f'"{node}"' for node in dependencies if node not in children)
        (directory / "snapshot.scm").write_text(
            f'((schema . 1) (id . "{name}") (pid . 0) (status . interrupted) '
            '(started . 100) (ended . 120) (command . ("build" "test")) '
            f'(roots . ({roots})) (nodes . ({" ".join(nodes)})))'
        )
        return self.env | {"GUIX_PROGRESS_STATE_DIRECTORY": str(directory.parent)}

    def process_stamp(self, pid):
        stat = Path(f"/proc/{pid}/stat").read_text()
        return stat[stat.rindex(")") + 2:].split()[19]

    def write_session(self, root, name, status, started, pid=0, command=("build", "test")):
        root = Path(root)
        directory = root / name
        directory.mkdir(parents=True, exist_ok=True)
        command_text = " ".join(f'"{part}"' for part in command)
        fields = [
            "(schema . 1)",
            f'(id . "{name}")',
            f"(pid . {pid})",
            f"(status . {status})",
            f"(started . {started})",
            f"(command . ({command_text}))",
            "(roots . ())",
            "(nodes . ())",
        ]
        if status == "running":
            boot = Path("/proc/sys/kernel/random/boot_id").read_text().strip()
            fields.extend([
                f'(boot-id . "{boot}")',
                f'(process-stamp . "{self.process_stamp(pid)}")',
                "(stage . building)",
            ])
        else:
            fields.append(f"(ended . {started + 1})")
        temporary = directory / "snapshot.tmp"
        temporary.write_text("(" + " ".join(fields) + ")")
        temporary.replace(directory / "snapshot.scm")
        return self.env | {"GUIX_PROGRESS_STATE_DIRECTORY": str(root)}

    def live_process(self):
        process = subprocess.Popen(["sleep", "60"])
        self.addCleanup(self.cleanup_process, process)
        return process

    def wait_tui(self, process, master):
        # A real terminal continuously consumes output, including redraws queued
        # by a burst of test keys.  Do that here instead of filling the PTY.
        deadline = time.monotonic() + 10
        while process.poll() is None and time.monotonic() < deadline:
            if select.select([master], [], [], 0.1)[0]:
                try:
                    self.terminal_output(master, os.read(master, 65536))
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
            viewer, master, slave, original = self.open_tui(columns=150)
            screen = self.read_until(viewer, master, b"COMMAND LOG")
            self.assertIn(b"\x1b[?1049h", screen)
            self.assertFalse(any(cell.bg == "green" for row in self.terminals[master][0].buffer.values()
                                 for cell in row.values()))  # No selection at startup.
            self.assertIn(b"COMMAND LOG", screen)
            self.assertIn(b"Builds", screen)
            self.assertIn(b"TARGET SYSTEM", screen)
            os.write(master, b"j")
            self.read_until(viewer, master, b"SELECTED DERIVATION")

            os.write(master, b"/progress-test-left\r")
            self.read_until(viewer, master, b"progress-test-left")
            os.write(master, b"\x1bOD\x1bOCTsajk\r")
            self.resize_tui(viewer, master, slave, columns=40, rows=8)
            self.read_until(viewer, master, b"Resize the terminal")
            self.resize_tui(viewer, master, slave, columns=130, rows=30)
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
            self.assertIn("(order . 0)", data)
            self.assertIn("(order . 3)", data)
            self.assertIn("(phase . generate)", data)
            journal = snapshot.with_name("events.scm").read_text()
            self.assertEqual(journal.count(" build-started "), 4)
            self.assertEqual(journal.count(" build-succeeded "), 4)
            plain = self.run_guix("progress", "--once").stdout
            self.assertIn("succeeded", plain)
            self.assertIn("Builds", plain)
            self.assertIn("[shared]", plain)
            self.assertIn("`- progress-test-shared", plain)
            self.assertNotIn("\x1b", plain)

    def test_02_tui_signal_restores_terminal(self):
        for sig in (signal.SIGINT, signal.SIGTERM):
            with self.subTest(signal=sig):
                viewer, master, slave, original = self.open_tui()
                self.read_frame(viewer, master)
                viewer.send_signal(sig)
                self.wait_tui(viewer, master)
                self.assertEqual(viewer.returncode, 0)
                self.assertEqual(termios.tcgetattr(slave), original)
                self.assertNotIn(1000 << 5, self.terminals[master][0].mode)

    def test_03_dry_run_does_not_build(self):
        env = self.env | {"GUIX_PROGRESS_TEST_NONCE": uuid.uuid4().hex[:12]}
        self.run_guix("progress", "--record-only", "--", "build", "--dry-run",
                      "--no-substitutes", "--no-grafts", "-f", "tests/fixtures/tree.scm", env=env)
        snapshot = self.latest()
        self.assertIn("(status . dry-run)", snapshot.read_text())
        self.assertNotIn(" build-started ", snapshot.with_name("events.scm").read_text())
        self.assertIn("known", self.run_guix("progress", "--once").stdout)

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
            first = self.run_guix("progress", "--once", env=env).stdout
            time.sleep(1.1)
            second = self.run_guix("progress", "--once", env=env).stdout
            # Host metrics and clock change; session and derivation durations must not.
            stable = lambda text: [
                re.search(r" - \d+:\d\d", line).group(0)
                if "GUIX PROGRESS" in line else line
                for line in text.splitlines()
                if "GUIX PROGRESS" in line or "cancelled" in line]
            self.assertEqual(stable(first), stable(second))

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

    def test_20_ncurses_keys_filter_and_details(self):
        env = self.recording_env("ncurses-keys", {f"job-{i:03}": [] for i in range(50)})
        viewer, master, slave, original = self.open_tui(
            env=env, command=("progress", "--session=ncurses-keys"))
        self.read_frame(viewer, master)
        screen = self.terminals[master][0]
        self.assertNotIn(1000 << 5, screen.mode)
        self.assertNotIn(1006 << 5, screen.mode)

        os.write(master, b"s")
        self.read_frame(viewer, master)
        screen = self.terminals[master][0]
        header = next(
            row for row in screen.buffer.values()
            if "STATE" in "".join(cell.data for _, cell in sorted(row.items()))
        )
        bold = [x for x, cell in sorted(header.items()) if cell.bold]
        underlined = [x for x, cell in sorted(header.items()) if cell.underscore]
        self.assertEqual(underlined, [36, 37, 38, 39, 40])
        self.assertTrue(all(x in bold for x in underlined))
        os.write(master, b"s")
        self.read_frame(viewer, master)

        def selected(name):
            return lambda lines: f" /output/{name}" in "\n".join(lines)

        os.write(master, b"\x1bOB")
        self.read_frame(viewer, master, selected("job-000"))
        os.write(master, b"\x1bOB")
        self.read_frame(viewer, master, selected("job-001"))
        os.write(master, b"\x1bOA")
        self.read_frame(viewer, master, selected("job-000"))
        os.write(master, b"\x1b[6~")
        self.read_frame(viewer, master, selected("job-014"))
        os.write(master, b"\x1b[5~")
        self.read_frame(viewer, master, selected("job-000"))
        os.write(master, b"/job-020\x7f1\r\x1bOB")
        self.read_frame(viewer, master, selected("job-021"))
        os.write(master, b"\r")
        self.read_frame(viewer, master, lambda lines: any("SELECTED DERIVATION" in s for s in lines)
                        and not any("Outputs:" in s for s in lines))
        os.write(master, b"\r")
        self.read_frame(viewer, master, selected("job-021"))
        # A standalone Escape adjacent to a letter must not swallow that letter.
        os.write(master, b"\x1bq")
        self.wait_tui(viewer, master)
        self.assertEqual(viewer.returncode, 0)
        self.assertEqual(termios.tcgetattr(slave), original)

    def test_21_wide_and_combining_log_text_wraps(self):
        env = self.recording_env("unicode-log", {"job": []}, logs=True)
        preview = Path(env["GUIX_PROGRESS_STATE_DIRECTORY"]) / "session/build-tail.scm"
        preview.write_text('((lines . ("' + "界" * 80 + '" "Cafe\u0301 茶")))')
        viewer, master, slave, original = self.open_tui(
            env=env, columns=80, rows=24,
            command=("progress", "--session=unicode-log"))
        self.read_frame(viewer, master)
        os.write(master, b"j")
        lines = self.read_frame(viewer, master, lambda lines: any("SELECTED DERIVATION" in s for s in lines))
        self.assertIn(" " + "界" * 39, lines)
        self.assertIn(" " + "界" * 2, lines)
        self.assertIn(" Café 茶", lines)
        self.assertTrue(lines[0].startswith(" GUIX PROGRESS"))
        os.write(master, b"q")
        self.wait_tui(viewer, master)

    def test_22_monochrome_terminal_and_f10(self):
        env = self.recording_env("monochrome", {"job": []}) | {"TERM": "vt100"}
        viewer, master, slave, original = self.open_tui(
            env=env, command=("progress", "--session=monochrome"))
        self.read_frame(viewer, master)
        os.write(master, b"j")
        self.read_frame(viewer, master, lambda lines: any("SELECTED DERIVATION" in s for s in lines))
        self.assertTrue(any(cell.reverse for row in self.terminals[master][0].buffer.values()
                            for cell in row.values()))
        os.write(master, b"q")
        self.wait_tui(viewer, master)
        self.assertEqual(viewer.returncode, 0)
        self.assertEqual(termios.tcgetattr(slave), original)

        viewer, master, slave, original = self.open_tui()
        self.read_frame(viewer, master)
        os.write(master, b"\x1b[21~")
        self.wait_tui(viewer, master)
        self.assertEqual(viewer.returncode, 0)
        self.assertEqual(termios.tcgetattr(slave), original)

    def test_23_exception_restores_terminal(self):
        viewer, master, slave, original = self.open_tui(
            command=("repl", "-L", "modules", "tests/fixtures/curses-error.scm"),
        )
        self.read_until(viewer, master, b"expected-viewer-error")
        self.wait_tui(viewer, master)
        self.assertEqual(viewer.returncode, 0)
        self.assertEqual(termios.tcgetattr(slave), original)
        self.assertNotIn(1000 << 5, self.terminals[master][0].mode)

    def test_12_direct_store_api_and_later_batches_from_a_script(self):
        result = self.run_guix("progress", "--record-only", "--", "repl",
                               "tests/fixtures/direct.scm")
        self.assertTrue(result.stdout.strip().startswith("/gnu/store/"))
        data = self.latest().read_text()
        self.assertIn("(status . succeeded)", data)
        self.assertEqual(data.count("(state . succeeded)"), 3)
        self.assertEqual(self.latest().with_name("events.scm").read_text().count(" plan "), 2)

    def test_13_selected_derivation_log_follows_live_output(self):
        env = self.env | {"GUIX_PROGRESS_TEST_NONCE": uuid.uuid4().hex[:12]}
        with tempfile.TemporaryFile() as output:
            build = subprocess.Popen(
                [GUIX, "progress", "--record-only", "--", "build", "--no-grafts", "--verbosity=0",
                 "-f", "tests/fixtures/logs.scm"], cwd=ROOT, env=env,
                stdout=output, stderr=output,
            )
            self.addCleanup(self.cleanup_process, build)

            def initial_tail():
                if not list(self.state.glob("*/snapshot.scm")):
                    return None
                snapshot = self.latest()
                for tail in snapshot.parent.glob("logs/*.scm"):
                    if ("derivation-log-11" in tail.read_text()
                            and "(state . building)" in snapshot.read_text()):
                        return snapshot
                return None

            snapshot = self.wait_for(initial_tail)
            self.assertIsNone(build.poll(), "initial logs were not published until after the build")
            self.assertIn("(state . building)", snapshot.read_text())
            viewer, master, slave, original = self.open_tui(rows=30)
            initial = "\n".join(self.read_frame(viewer, master))
            self.assertIn("COMMAND LOG", initial)
            self.assertNotIn("SELECTED DERIVATION", initial)
            os.write(master, b"j")
            pane_rows = self.read_frame(viewer, master, lambda lines: any("SELECTED DERIVATION" in s for s in lines))
            screen = "\n".join(pane_rows)
            self.assertIn("BUILD LOG", screen)
            log_lines = [line for line in pane_rows if "derivation-log-" in line]
            self.assertEqual(len(log_lines), 10)
            self.assertNotIn("derivation-log-live-update", screen)
            for number in range(2, 12):
                self.assertIn(f"derivation-log-{number:02}", screen)
            self.assertNotIn("derivation-log-00", screen)
            self.assertNotIn("derivation-log-01", screen)
            output_row = next(i for i, line in enumerate(pane_rows) if "Outputs:" in line)
            log_row = next(i for i, line in enumerate(pane_rows) if "derivation-log-02" in line)
            selected_row = next(i for i, line in enumerate(pane_rows)
                                if "SELECTED DERIVATION" in line)
            self.assertLess(selected_row, output_row)
            self.assertLess(output_row, log_row)
            self.read_frame(viewer, master, lambda lines: any("derivation-log-live-update" in s for s in lines))
            self.assertIsNone(build.poll(), "live update was only displayed after completion")
            os.write(master, b"\x1b")
            self.read_frame(viewer, master, lambda lines: any("COMMAND LOG" in s for s in lines))
            os.write(master, b"j")
            self.read_frame(viewer, master, lambda lines: any("SELECTED DERIVATION" in s for s in lines))
            os.write(master, b"q")
            self.wait_tui(viewer, master)
            self.assertEqual(termios.tcgetattr(slave), original)
            build.wait(timeout=30)
            output.seek(0)
            captured = output.read().decode()
            self.assertEqual(build.returncode, 0, captured[-5000:])
            self.assertNotIn("derivation-log-", captured)

    def test_14_command_log_updates_without_a_derivation(self):
        with tempfile.TemporaryFile() as output:
            command = subprocess.Popen(
                [GUIX, "progress", "--record-only", "--", "repl",
                 "tests/fixtures/command-logs.scm"], cwd=ROOT, env=self.env,
                stdout=output, stderr=output,
            )
            self.addCleanup(self.cleanup_process, command)

            def initial_tail():
                if not list(self.state.glob("*/snapshot.scm")):
                    return None
                snapshot = self.latest()
                tail = snapshot.parent / "command-log.scm"
                return tail.exists() and "command-error-line" in tail.read_text()

            self.wait_for(initial_tail)
            viewer, master, slave, original = self.open_tui(rows=34)
            screen = self.read_until(viewer, master, b"command-error-line")
            self.assertIn(b"COMMAND LOG", screen)
            self.assertNotIn(b"command-out-00", screen)
            self.read_until(viewer, master, b"command-child-live-update")
            os.write(master, b"q")
            self.wait_tui(viewer, master)
            self.assertEqual(termios.tcgetattr(slave), original)
            command.wait(timeout=30)
            self.assertEqual(command.returncode, 0)

    def test_15_binary_stdout_is_forwarded_unchanged(self):
        command = subprocess.run(
            [GUIX, "progress", "--record-only", "--", "repl", "tests/fixtures/binary-output.scm"],
            cwd=ROOT, env=self.env, capture_output=True, timeout=30,
        )
        self.assertEqual(command.returncode, 0, command.stderr)
        self.assertEqual(command.stdout, bytes(range(256)) + "prefix:€\n".encode())
        tail = self.latest().parent / "command-log.scm"
        self.assertIn("prefix:€", tail.read_text())

    def test_16_historical_gzip_log_is_read_locally(self):
        directory = self.state / "legacy-log-test"
        directory.mkdir()
        logfile = directory / "build.log.gz"
        with gzip.open(logfile, "wt") as output:
            output.write("".join(f"legacy-line-{i:02}\n" for i in range(20)))
        (directory / "snapshot.scm").write_text(
            '((schema . 1) (id . "legacy-log-test") (pid . 0) (status . succeeded) '
            '(started . 9999999999) (ended . 9999999999) (command . ("build" "legacy")) '
            '(roots . ("legacy")) (nodes . (((id . "legacy") (name . "legacy") '
            '(kind . build) (state . succeeded) (outputs . ("/output")) '
            f'(log . "{logfile}")))))'
        )
        viewer, master, slave, original = self.open_tui(
            rows=34, command=("progress", "--session=legacy-log-test"))
        self.read_until(viewer, master, b"COMMAND LOG")
        os.write(master, b"j")
        screen = self.read_until(viewer, master, b"legacy-line-19")
        self.assertIn(b"legacy-line-10", screen)
        self.assertNotIn(b"legacy-line-09", screen)
        os.write(master, b"q")
        self.wait_tui(viewer, master)

    def test_17_shared_occurrence_navigation_does_not_loop(self):
        env = self.recording_env("shared-navigation", {
            "root": ["left", "right"], "left": ["shared"],
            "right": ["shared"], "shared": [], "zz-after": [],
        })
        viewer, master, slave, original = self.open_tui(
            env=env, command=("progress", "--session=shared-navigation"))
        self.read_frame(viewer, master)

        def selected_name(name):
            return lambda lines: f" /output/{name}" in "\n".join(lines)

        # Stop on the second occurrence, wait through a refresh, then move past it.
        os.write(master, b"jjjjj")
        lines = self.read_frame(viewer, master, selected_name("shared"))
        self.assertIn("[shared]", "\n".join(lines))
        time.sleep(0.6)
        os.write(master, b"j")
        self.read_frame(viewer, master, selected_name("zz-after"))
        os.write(master, b"k")
        self.read_frame(viewer, master, selected_name("shared"))
        os.write(master, b"k")
        self.read_frame(viewer, master, selected_name("right"))
        os.write(master, b"q")
        self.wait_tui(viewer, master)

    def test_18_wheel_bursts_scroll_one_line_and_selection_stays_available(self):
        env = self.recording_env("wheel-navigation", {f"job-{i:03}": [] for i in range(200)})
        viewer, master, slave, original = self.open_tui(
            env=env, command=("progress", "--session=wheel-navigation"))
        self.read_frame(viewer, master)
        screen = self.terminals[master][0]
        self.assertNotIn(1000 << 5, screen.mode)
        self.assertNotIn(1006 << 5, screen.mode)
        os.write(master, b"\x1bOB" * 4)
        self.read_frame(viewer, master, lambda lines: " /output/job-000" in "\n".join(lines), timeout=3)
        os.write(master, b"\x1bOB" * 4)
        self.read_frame(viewer, master, lambda lines: " /output/job-001" in "\n".join(lines), timeout=3)
        os.write(master, b"\x1bOA" * 4)
        self.read_frame(viewer, master, lambda lines: " /output/job-000" in "\n".join(lines), timeout=3)
        started = time.monotonic()
        os.write(master, b"j" * 99)
        self.read_frame(viewer, master, lambda lines: " /output/job-099" in "\n".join(lines), timeout=3)
        self.assertLess(time.monotonic() - started, 3)
        os.write(master, b"k" * 99)
        self.read_frame(viewer, master, lambda lines: " /output/job-000" in "\n".join(lines), timeout=3)
        os.write(master, b"q")
        self.read_until(viewer, master, b"\x1b[?1049l")
        self.assertNotIn(1000 << 5, screen.mode)
        self.assertNotIn(1006 << 5, screen.mode)
        self.wait_tui(viewer, master)
        self.assertEqual(termios.tcgetattr(slave), original)

    def test_19_escape_without_command_logs_restores_the_header(self):
        env = self.recording_env("empty-command-log", {f"job-{i:03}": [] for i in range(30)}, logs=True)
        viewer, master, slave, original = self.open_tui(
            env=env, rows=14, command=("progress", "--session=empty-command-log"))
        self.read_frame(viewer, master)
        for _ in range(3):
            os.write(master, b"j" * 25)
            self.read_frame(viewer, master, lambda lines: any("SELECTED DERIVATION" in s for s in lines))
            os.write(master, b"\x1b")
            lines = self.read_frame(viewer, master, lambda lines: any("COMMAND LOG" in s for s in lines))
            self.assertEqual(len(lines), 14)
            self.assertTrue(lines[0].startswith(" GUIX PROGRESS"))
            self.assertIn("empty-command-log - 0:20", lines[0])
            self.assertIn("No command output available yet.", lines[-1])
            self.assertNotIn("q Quit", "\n".join(lines))
            self.assertNotIn("SELECTED DERIVATION", "\n".join(lines))
            self.assertNotIn("log-09", "\n".join(lines))
        os.write(master, b"q")
        self.wait_tui(viewer, master)

    def test_32_header_metrics_align_and_clock_reaches_right_edge(self):
        env = self.recording_env("header-metrics", {"job": []})
        viewer, master, slave, original = self.open_tui(
            env=env, command=("progress", "--session=header-metrics"))
        for columns in (130, 100, 160):
            if columns != 130:
                self.resize_tui(viewer, master, slave, columns, 30)
            lines = self.read_frame(
                viewer, master,
                lambda lines: re.search(r"\d\d:\d\d:\d\d$", lines[0]) is not None)
            self.assertEqual(len(lines[0]), columns)
            self.assertIn("header-metrics - 0:20", lines[0])
            self.assertNotIn("elapsed", "\n".join(lines[:8]))
            self.assertTrue(lines[4].startswith(" MEM"))
            self.assertTrue(lines[5].startswith(" DISK"))
            self.assertTrue(lines[6].startswith(" LOAD"))
            if columns >= 130:
                ends = []
                for line in lines[4:7]:
                    values = list(re.finditer(
                        r"(?:total|used|free|1 min|5 min|15 min):\s+([\d.]+)", line))
                    self.assertEqual(len(values), 3, line)
                    ends.append([value.end(1) for value in values])
                self.assertEqual(ends[0], ends[1])
                self.assertEqual(ends[0], ends[2])
        os.write(master, b"q")
        self.wait_tui(viewer, master)

    def test_33_local_launcher_overrides_installed_channels_without_test_hooks(self):
        recorded = self.recording_env("local-launcher", {"job": []})
        env = os.environ | {
            "GUIX_PROGRESS_STATE_DIRECTORY": recorded["GUIX_PROGRESS_STATE_DIRECTORY"],
            "TERM": "xterm-256color",
        }
        viewer, master, slave, original = self.open_tui(
            env=env, guix=str(ROOT / "pre-inst-env"),
            command=("guix", "progress", "--session=local-launcher"))
        lines = self.read_frame(viewer, master)
        self.assertIn("local-launcher - 0:20", lines[0])
        self.assertTrue(lines[5].startswith(" DISK"))
        self.assertIn("total:", lines[5])
        self.assertRegex(lines[0], r"\d\d:\d\d:\d\d$")
        os.write(master, b"q")
        self.wait_tui(viewer, master)


    def test_25_list_sessions_reports_sorted_date_status_and_command(self):
        env = self.recording_env("list-report", {"job": []})
        state = Path(env["GUIX_PROGRESS_STATE_DIRECTORY"])
        env = self.write_session(state, "list-later", "succeeded", 200,
                                 command=("build", "later"))
        output = self.run_guix("progress", "--list-sessions", env=env).stdout
        lines = output.splitlines()
        self.assertIn("STARTED", lines[0])
        self.assertIn("STATUS", lines[0])
        self.assertIn("SESSION", lines[0])
        self.assertIn("COMMAND", lines[0])
        later = next(line for line in lines if "list-later" in line)
        earlier = next(line for line in lines if "list-report" in line)
        self.assertLess(lines.index(later), lines.index(earlier))
        self.assertRegex(later, r"^\d{4}-\d{2}-\d{2} ")
        self.assertIn("succeeded", later)
        self.assertIn("build later", later)
        self.assertIn("interrupted", earlier)
        self.assertIn("build test", earlier)

    def test_26_empty_start_browser_selects_an_archived_session(self):
        env = self.recording_env("browse-archive", {"job": []})
        viewer, master, slave, original = self.open_tui(env=env)
        lines = self.read_frame(
            viewer, master,
            lambda lines: any("SELECT SESSION" in line for line in lines))
        screen = "\n".join(lines)
        self.assertIn("browse-archive", screen)
        self.assertIn("interrupted", screen)
        self.assertIn("build test", screen)
        os.write(master, b"\r")
        lines = self.read_frame(
            viewer, master,
            lambda lines: any("GUIX PROGRESS - 1/1 - browse-archive" in line
                              for line in lines))
        os.write(master, b"q")
        self.wait_tui(viewer, master)
        self.assertEqual(viewer.returncode, 0)
        self.assertEqual(termios.tcgetattr(slave), original)

    def test_27_tab_cycles_only_active_sessions(self):
        root = Path(self.temporary.name) / "active-tabs"
        now = int(time.time())
        old_process = self.live_process()
        new_process = self.live_process()
        env = self.write_session(root, "tab-old", "running", now - 10,
                                 pid=old_process.pid)
        env = self.write_session(root, "tab-new", "running", now,
                                 pid=new_process.pid)
        env = self.write_session(root, "tab-archive", "succeeded", now - 20)
        viewer, master, slave, original = self.open_tui(env=env)
        self.read_frame(viewer, master,
                        lambda lines: any("GUIX PROGRESS - 1/2 - tab-new" in line
                                          for line in lines))
        os.write(master, b"\t")
        self.read_frame(viewer, master,
                        lambda lines: any("GUIX PROGRESS - 2/2 - tab-old" in line
                                          for line in lines))
        os.write(master, b"\t")
        self.read_frame(viewer, master,
                        lambda lines: any("GUIX PROGRESS - 1/2 - tab-new" in line
                                          for line in lines))
        os.write(master, b"q")
        self.wait_tui(viewer, master)
        self.assertEqual(viewer.returncode, 0)
        self.assertEqual(termios.tcgetattr(slave), original)

    def test_28_completed_session_stays_active_when_new_sessions_arrive(self):
        root = Path(self.temporary.name) / "session-retention"
        first = self.live_process()
        now = int(time.time())
        env = self.write_session(root, "retention-a", "running", now,
                                 pid=first.pid)
        viewer, master, slave, original = self.open_tui(env=env)
        self.read_frame(viewer, master,
                        lambda lines: any("GUIX PROGRESS - 1/1 - retention-a" in line
                                          for line in lines))
        self.write_session(root, "retention-a", "succeeded", now)
        time.sleep(0.7)
        second = self.live_process()
        self.write_session(root, "retention-b", "running", now + 1,
                           pid=second.pid)
        self.read_frame(viewer, master,
                        lambda lines: any("GUIX PROGRESS - 1/2 - retention-a" in line
                                          for line in lines))
        os.write(master, b"\t")
        self.read_frame(viewer, master,
                        lambda lines: any("GUIX PROGRESS - 2/2 - retention-b" in line
                                          for line in lines))
        os.write(master, b"q")
        self.wait_tui(viewer, master)
        self.assertEqual(viewer.returncode, 0)
        self.assertEqual(termios.tcgetattr(slave), original)

    def test_29_new_session_replaces_an_empty_browser(self):
        root = Path(self.temporary.name) / "auto-browser"
        env = self.env | {"GUIX_PROGRESS_STATE_DIRECTORY": str(root)}
        viewer, master, slave, original = self.open_tui(env=env)
        self.read_frame(viewer, master,
                        lambda lines: any("SELECT SESSION" in line
                                          and "GUIX PROGRESS" in line
                                          for line in lines))
        process = self.live_process()
        self.write_session(root, "auto-new", "running", int(time.time()),
                           pid=process.pid)
        self.read_frame(viewer, master,
                        lambda lines: any("GUIX PROGRESS - 1/1 - auto-new" in line
                                          for line in lines))
        os.write(master, b"q")
        self.wait_tui(viewer, master)
        self.assertEqual(viewer.returncode, 0)
        self.assertEqual(termios.tcgetattr(slave), original)

    def test_30_session_option_opens_the_browser_directly(self):
        env = self.recording_env("session-browser-option", {"job": []})
        viewer, master, slave, original = self.open_tui(
            env=env, command=("progress", "--session"))
        self.read_frame(viewer, master,
                        lambda lines: any("SELECT SESSION" in line
                                          for line in lines))
        os.write(master, b"\r")
        self.read_frame(
            viewer, master,
            lambda lines: any("GUIX PROGRESS - 1/1 - session-browser-option" in line
                              for line in lines))
        os.write(master, b"q")
        self.wait_tui(viewer, master)
        self.assertEqual(viewer.returncode, 0)
        self.assertEqual(termios.tcgetattr(slave), original)

    def test_31_s_key_opens_the_session_browser(self):
        root = Path(self.temporary.name) / "s-browser"
        now = int(time.time())
        process = self.live_process()
        env = self.write_session(root, "s-current", "running", now,
                                 pid=process.pid)
        self.write_session(root, "s-archived", "succeeded", now - 10)
        viewer, master, slave, original = self.open_tui(env=env)
        self.read_frame(viewer, master,
                        lambda lines: any("GUIX PROGRESS - 1/1 - s-current" in line
                                          for line in lines))
        os.write(master, b"S")
        lines = self.read_frame(viewer, master,
                                lambda lines: any("SELECT SESSION" in line
                                                  for line in lines))
        self.assertIn("s-archived", "\n".join(lines))
        os.write(master, b"q")
        self.read_frame(viewer, master,
                        lambda lines: any("GUIX PROGRESS - 1/1 - s-current" in line
                                          for line in lines))
        os.write(master, b"S")
        self.read_frame(viewer, master,
                        lambda lines: any("SELECT SESSION" in line
                                          for line in lines))
        os.write(master, b"j\r")
        self.read_frame(viewer, master,
                        lambda lines: any("GUIX PROGRESS - 2/2 - s-archived" in line
                                          for line in lines))
        os.write(master, b"q")
        self.wait_tui(viewer, master)
        self.assertEqual(viewer.returncode, 0)
        self.assertEqual(termios.tcgetattr(slave), original)

    def test_24_channel_bundles_ncurses_without_a_user_installation(self):
        build = self.run_guix("repl", "tests/channel.scm")
        channel, profile = build.stdout.strip().splitlines()[-2:]
        for suffix in ("share/guile/site/3.0/guix/extensions/progress.scm",
                       "lib/guile/3.0/site-ccache/guix/extensions/progress.go",
                       "share/guile/site/3.0/ncurses/curses.scm",
                       "lib/guile/3.0/site-ccache/ncurses/curses.go",
                       "lib/guile/3.0/libguile-ncurses.so"):
            self.assertTrue((Path(channel) / suffix).exists(), suffix)
        references = self.run_guix("gc", "--references", channel).stdout
        self.assertIn("-guile-ncurses-", references)

        home = Path(self.temporary.name) / "channel-user"
        home.mkdir()
        # No GUILE_LOAD_PATH, GUILE_LOAD_COMPILED_PATH, extension override,
        # dev manifest, existing user profile, or separately installed library.
        env = {"HOME": str(home), "PATH": os.defpath, "LANG": "C.UTF-8",
               "TERM": "xterm-256color", "GUIX_PROGRESS_STATE_DIRECTORY": str(home / "state")}
        guix = str(Path(profile) / "bin/guix")
        result = subprocess.run(
            [guix, "repl", "tests/fixtures/channel-runtime.scm"],
            cwd=ROOT, env=env, capture_output=True, text=True, timeout=30,
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("channel-runtime-ok", result.stdout)
        self.assertIn(channel + "/share/guile/site/3.0/ncurses/curses.scm", result.stdout)
        self.assertIn(channel + "/lib/guile/3.0/site-ccache/ncurses/curses.go", result.stdout)

        viewer, master, slave, original = self.open_tui(env=env, guix=guix)
        lines = self.read_frame(viewer, master)
        self.assertIn("No recorded sessions", "\n".join(lines))
        os.write(master, b"q")
        self.wait_tui(viewer, master)
        self.assertEqual(viewer.returncode, 0)
        self.assertEqual(termios.tcgetattr(slave), original)


if __name__ == "__main__":
    unittest.main(verbosity=2)
