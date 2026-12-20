#!/usr/bin/env python3
"""Measure org-glance pickers through redisplay, first input and cancellation."""

import argparse
import errno
import fcntl
import json
import math
import os
from pathlib import Path
import pty
import re
import select
import shutil
import signal
import struct
import subprocess
import tempfile
import termios
import time

ROOT = Path(__file__).resolve().parents[1]
TERMINAL_ROWS = 30
TERMINAL_COLUMNS = 120
TERMINAL_BUFFER_BYTES = 64 * 1024
TERMINAL_DIAGNOSTIC_BYTES = 2000
DEFAULT_HEADLINE_COUNT = 1000
DEFAULT_WARM_SAMPLES = 5
DEFAULT_TIMEOUT_SECONDS = 120
COMMANDS = {
    "open": (b"j", b"Open:"),
    "overview": (b"o", b"Overview tag"),
    "materialize": (b"m", b"Headline:"),
}
PHASES = ("menu", "dispatch", "prompt", "display", "input", "exit")
MARKER = re.compile(rb"\x1b\]777;org-glance;([a-z]+)\x07")


class Terminal:
    def __init__(self, argv: list[str], env: dict[str, str], timeout: float) -> None:
        self.timeout = timeout
        self.output = b""
        self.pid, self.fd = pty.fork()
        if self.pid == 0:
            try:
                size = struct.pack("HHHH", TERMINAL_ROWS, TERMINAL_COLUMNS, 0, 0)
                fcntl.ioctl(0, termios.TIOCSWINSZ, size)
                os.chdir(env["HOME"])
                os.execve(argv[0], argv, env)
            finally:
                os._exit(127)

    def __enter__(self):
        return self

    def __exit__(self, *_):
        os.close(self.fd)
        if self.pid is not None:
            os.kill(self.pid, signal.SIGKILL)
            os.waitpid(self.pid, 0)

    def send(self, keys: bytes) -> None:
        os.write(self.fd, keys)

    def read(self, deadline: float) -> bytes:
        if not select.select([self.fd], [], [], max(0, deadline - time.monotonic()))[0]:
            raise TimeoutError("Terminal deadline exceeded")
        try:
            return os.read(self.fd, TERMINAL_BUFFER_BYTES)
        except OSError as err:
            if err.errno != errno.EIO:
                raise
            return b""

    def expect(self, stage: str) -> bytes:
        deadline = time.monotonic() + self.timeout
        while time.monotonic() < deadline:
            match = MARKER.search(self.output)
            if match:
                if match[1] != stage.encode("ascii"):
                    raise RuntimeError(f"Expected {stage}, received {match[1]!r}")
                output, self.output = self.output[:match.start()], self.output[match.end():]
                return output
            try:
                chunk = self.read(deadline)
            except TimeoutError:
                break
            if not chunk:
                break
            self.output = (self.output + chunk)[-TERMINAL_BUFFER_BYTES:]
        tail = self.output[-TERMINAL_DIAGNOSTIC_BYTES:]
        raise RuntimeError(f"Missing terminal stage {stage}: {tail!r}")

    def finish(self) -> None:
        if self.pid is None:
            return
        self.send(b"\x18\x03")
        deadline = time.monotonic() + self.timeout
        while time.monotonic() < deadline:
            if not self.read(deadline):
                _, status = os.waitpid(self.pid, 0)
                self.pid = None
                if status:
                    raise RuntimeError(f"Terminal Emacs exited with wait status {status}")
                return
        raise TimeoutError("Terminal Emacs did not exit")


def scenarios_for(samples: int) -> list[str]:
    return ["first", *(["warm"] * samples), "edited"]


def validate_samples(records, command, size, samples):
    """Reject incomplete, stale or inconsistent observations for COMMAND."""
    scenarios = scenarios_for(samples)
    if len(records) != len(scenarios):
        raise ValueError(f"{command}: wrong sample count")
    initial = records[0].get("fingerprint")
    for record, scenario in zip(records, scenarios):
        edited = scenario == "edited"
        expected = 1 if command == "overview" else size
        fingerprint = record.get("fingerprint")
        if (record.get("command") != command or record.get("scenario") != scenario
                or record.get("outcome") != "quit"
                or record.get("candidates") != expected + edited
                or record.get("displayed") != expected + edited
                or record.get("matches") != int(edited)
                or not isinstance(fingerprint, str) or not re.fullmatch(r"[0-9a-f]{64}", fingerprint)
                or (fingerprint == initial) == edited):
            raise ValueError(f"{command}/{scenario}: unexpected picker evidence: {record}")
        decodes = record.get("deserializations")
        if type(decodes) is not int or decodes < 0:
            raise ValueError(f"{command}/{scenario}: invalid decode count")
        phases = record.get("phases", {})
        if tuple(phases) != PHASES:
            raise ValueError(f"{command}/{scenario}: missing or unordered phases")
        previous = {"ms": 0, "gcs": 0, "gc-ms": 0}
        for phase in PHASES:
            current = phases[phase]
            for key, lower in previous.items():
                value = current.get(key)
                if (type(value) not in (int, float) or not math.isfinite(value)
                        or value < lower or (key == "gcs" and type(value) is not int)):
                    raise ValueError(f"{command}/{scenario}/{phase}: invalid {key}")
            previous = {key: current[key] for key in previous}


def drive_sample(terminal: Terminal, command: str) -> dict[str, float]:
    timings = {}
    suffix, prompt = COMMANDS[command]
    for stage, keys, visible in (
        ("menu", b"\x18j", b"Open link"),
        ("display", suffix, prompt),
        ("input", b"z", None),
        ("exit", b"\x07", None),
    ):
        start = time.monotonic()
        terminal.send(keys)
        output = terminal.expect(stage)
        timings[stage] = 1000 * (time.monotonic() - start)
        if visible and visible not in output:
            raise RuntimeError(f"{command}: {stage} marker lacked visible text {visible!r}")
    terminal.expect("record")
    return timings


def measure(argv, env, directory, command, args):
    graph = directory / "graph"
    graph.mkdir()
    records_path = directory / "records.jsonl"
    env = dict(env, OG_TERMINAL_GRAPH=str(graph), OG_TERMINAL_RECORDS=str(records_path),
               OG_TERMINAL_SIZE=str(args.size))

    def writer(action):
        result = subprocess.run(argv[:1] + ["--batch"] + argv[1:] +
                                ["-f", f"org-glance-terminal-bench:{action}"],
                                cwd=env["HOME"], env=env, capture_output=True, text=True,
                                timeout=args.timeout)
        if result.returncode:
            raise RuntimeError(f"{command}/{action}: {result.stderr}")

    writer("seed")
    scenarios = scenarios_for(args.samples)
    with Terminal(argv + ["-nw", "--eval",
                  "(add-hook 'emacs-startup-hook #'org-glance-terminal-bench:run)"],
                  env, args.timeout) as terminal:
        terminal.expect("ready")
        timings = []
        for scenario in scenarios:
            if scenario == "edited":
                writer("edit")
            timings.append(drive_sample(terminal, command))
        terminal.finish()
    records = [json.loads(line) for line in records_path.read_text().splitlines()]
    for record, scenario, terminal_ms in zip(records, scenarios, timings):
        record.update(scenario=scenario, **{"terminal-ms": terminal_ms})
    validate_samples(records, command, args.size, args.samples)
    return records


def positive(value: str) -> int:
    number = int(value)
    if number < 1:
        raise argparse.ArgumentTypeError("must be a positive integer")
    return number


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--emacs", default="emacs", help="Emacs executable")
    parser.add_argument("--vertico", type=Path, required=True, help="directory containing vertico.el")
    parser.add_argument("--packages", type=Path, help="dependency directory (default .eask/<version>/elpa)")
    parser.add_argument("--size", type=positive, default=DEFAULT_HEADLINE_COUNT,
                        help="synthetic headlines per graph")
    parser.add_argument("--samples", type=positive, default=DEFAULT_WARM_SAMPLES,
                        help="warm repeats per key sequence")
    parser.add_argument("--timeout", type=positive, default=DEFAULT_TIMEOUT_SECONDS,
                        help="seconds per stage or writer process")
    args = parser.parse_args()
    emacs = shutil.which(os.path.expanduser(args.emacs))
    if not emacs:
        parser.error("--emacs executable was not found")
    emacs = os.path.abspath(emacs)
    vertico = args.vertico.expanduser().resolve()
    if not (vertico / "vertico.el").is_file():
        parser.error("--vertico must contain vertico.el")
    with tempfile.TemporaryDirectory(prefix="org-glance-picker-") as temporary:
        home = Path(temporary)
        env = dict(os.environ, HOME=temporary, TERM="vt100",
                   XDG_CONFIG_HOME=str(home / "config"), XDG_CACHE_HOME=str(home / "cache"),
                   GLANCE_CONFIG_FILE=str(home / "config.json"))
        for key in list(env):
            if key == "EMACSLOADPATH" or key.startswith("GIT_"):
                del env[key]
        version = subprocess.check_output(
            [emacs, "-Q", "--batch", "--eval", "(princ emacs-version)"],
            env=env, text=True, timeout=args.timeout)
        packages = (args.packages or ROOT / ".eask" / version / "elpa").expanduser().resolve()
        if not packages.is_dir():
            parser.error(f"dependency directory {packages} is missing; run eask install-deps")
        checkout = home / "checkout"
        shutil.copytree(ROOT / "src", checkout / "src",
                        ignore=shutil.ignore_patterns("*.elc", "*.eln", "__pycache__"))
        shutil.copyfile(ROOT / "org-glance.el", checkout / "org-glance.el")
        test = checkout / "test"
        test.mkdir()
        for name in ("bench-common.el", "bench-graph.el", "bench-picker-terminal.el", "test-helpers.el"):
            shutil.copyfile(ROOT / "test" / name, test / name)
        dependencies = [path for path in sorted(packages.iterdir())
                        if path.is_dir() and path.name != "archives"]
        paths = [test, vertico, checkout, checkout / "src/data", checkout / "src/view", *dependencies]
        argv = [emacs, "-Q", "--no-site-lisp"]
        for path in paths:
            argv += ["-L", str(path)]
        argv += ["-l", "bench-picker-terminal"]
        samples = []
        for command in COMMANDS:
            directory = home / command
            directory.mkdir()
            samples.extend(measure(argv, env, directory, command, args))
        print(json.dumps({"emacs": version, "backend": "terminal-vertico",
                          "source-mode": "source", "size": args.size, "samples": samples}, indent=2))


if __name__ == "__main__":
    main()
