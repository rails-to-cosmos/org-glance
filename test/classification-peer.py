"""Check independent settings against a running Glance daemon and its restart.

From the org-glance checkout, install Eask dependencies and run
GLANCE_BIN="$(command -v glance)" python3 test/classification-peer.py
OG_HOME selects a checkout and OG_DEPS selects the checkout holding .eask.
Both default to the repository containing this script. Glance defaults to PATH.
"""
import contextlib
import hashlib
import json
import os
from pathlib import Path
import selectors
import socket
import subprocess
import tempfile
import time
from urllib.parse import urlencode
from urllib.request import Request, urlopen

WORDS = ["PLAN", "DROP", "GAINS", "LOCAL", "COMMENT"]


@contextlib.contextmanager
def process(args, **kwargs):
    child = subprocess.Popen(args, **kwargs)
    try:
        yield child
    finally:
        if child.poll() is None:
            child.terminate()
            try:
                child.wait(timeout=5)
            except subprocess.TimeoutExpired:
                child.kill()
                child.wait()


def observe(port, changed):
    def rows(query):
        params = urlencode(dict(q=query, limit=100))
        request = Request(f"http://127.0.0.1:{port}/headlines?{params}",
                          headers={"X-Glance-Tag-Authority": "classification"})
        with urlopen(request, timeout=5) as response:
            return json.load(response)["rows"]

    deadline = time.monotonic() + 30
    while True:
        try:
            all_rows = rows("sort:title")
            visible = [r["cells"]["state"] for r in all_rows]
            if ("GAINS" in visible) == changed and ("DROP" in visible) != changed:
                break
            if time.monotonic() > deadline:
                raise RuntimeError(f"Glance settings did not settle: {visible}")
            time.sleep(.1)
        except OSError:
            if time.monotonic() > deadline:
                raise
            time.sleep(.1)
    cells = {row["headlineId"]: row["cells"] for row in all_rows}
    assert len(cells) == len(all_rows) == 12
    filters = [[r["headlineId"] for r in rows(f"state:{word} sort:title")]
               for word in WORDS]
    return cells, filters


def run(root):
    env = dict(os.environ, IROOT=str(root), GLANCE_TAG_AUTHORITY_TOKEN="classification")
    config = root / "glance-fixture.json"

    def configure_glance(words):
        settings = {"format": 1, "todoCycles": [{"active": words}],
                    "tags": {"book": {"todoCycles": [{"inactive": ["BOOKCYCLE"]}]}}}
        staged = config.with_suffix(".tmp")
        staged.write_text(json.dumps(settings, indent=2, sort_keys=True) + "\n")
        staged.replace(config)
    repo = Path(__file__).resolve().parents[1]
    home = Path(env.get("OG_HOME", repo))
    deps = Path(env.get("OG_DEPS", repo))
    libraries = sorted(p for p in deps.glob(".eask/*/elpa/*")
                       if p.is_dir() and not p.name.startswith("org-glance-"))
    if not libraries:
        raise RuntimeError(f"Run eask install-deps in {deps} first")
    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        port = sock.getsockname()[1]
    command = [env.get("GLANCE_BIN", "glance"), "serve", "--dir", str(root), "--port", str(port),
               "--config", str(config)]
    peer = ["emacs", "-Q", "--batch"]
    for library in libraries:
        peer.extend(["-L", str(library)])
    peer.extend(["-l", str(home / "test/test-helpers.el"),
                 "-l", str(Path(__file__).with_suffix(".el")),
                 "-f", "org-glance-test:classification-peer"])
    observations = []
    with process(peer, env=env, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                 text=True) as emacs:
        def answer():
            with selectors.DefaultSelector() as selector:
                selector.register(emacs.stdout, selectors.EVENT_READ)
                if not selector.select(timeout=60):
                    raise TimeoutError("Emacs did not return fixture rows")
            line = emacs.stdout.readline()
            if not line:
                raise RuntimeError("Emacs exited before completing the fixture")
            return json.loads(line)

        def sample(phase, answers):
            points, filters = answers
            cells, queries = observe(port, phase != "before")
            digests = {str(f): hashlib.sha256(f.read_bytes()).hexdigest()
                       for f in root.rglob("data.org")}
            assert len(digests) == 12
            observations.append((points, filters, cells, queries, digests))
            print(phase, json.dumps([points, filters, cells, queries]), flush=True)
            emacs.stdin.write("continue\n")
            emacs.stdin.flush()

        first = answer()
        configure_glance(["PLAN", "DROP", "COMMENT"])
        with process(command, env=env, stdout=subprocess.DEVNULL):
            sample("before", first)
            configure_glance(["PLAN", "GAINS"])
            sample("after", answer())
        with process(command, env=env, stdout=subprocess.DEVNULL):
            sample("rebuilt", answer())
        assert emacs.wait(timeout=10) == 0
    return observations


def verify(observations):
    before, after, rebuilt = observations
    assert before[4] == after[4] == rebuilt[4]
    assert after == rebuilt, "immediate reads differ from reconciled classification"
    for changed, (points, filters, cells, queries, _) in enumerate(observations):
        assert [point[0] for point in points] == sorted(cells), "missing or misordered point IDs"
        assert len(filters) == len(queries) == len(WORDS), (len(filters), len(queries))
        for i, (logical, state, title, priority, comment) in enumerate(points, 1):
            row = cells[logical]
            assert state == (row["state"] or ""), (i, state, row)
            assert priority == (row["priority"] and row["priority"][2]), (i, row)
            # Glance retains the COMMENT marker in the displayed title.
            assert comment == (i == (9 if changed else 10)), (i, comment)
            assert ("COMMENT " if comment else "") + title == row["title"], (i, title, row)
        for word, actual, query in zip(WORDS, filters, queries):
            assert actual == sorted(query), (word, actual, query)
            assert query == sorted(actual, key=lambda x: cells[x]["title"].casefold()), (word, query)
        expected = [[1, 6, 11], [] if changed else [2, 10], [7, 12] if changed else [],
                    [5], [] if changed else [9]]
        assert [[int(x[-3:]) for x in ids] for ids in filters] == expected
    print("Hot settings, restart, state filters, order and COMMENT checks passed")


if __name__ == "__main__":
    if not __debug__:
        raise RuntimeError("Enable Python assertions for this test")
    with tempfile.TemporaryDirectory() as directory:
        verify(run(Path(directory)))
