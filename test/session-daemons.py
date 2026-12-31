"""Check graph handoff among three foreground Emacs daemons on Linux.

Run from a checkout with Eask dependencies installed. All daemons, worker
processes and graph files use a disposable home shared by this test alone.
"""
from contextlib import ExitStack
import json
import os
from pathlib import Path
import subprocess
import tempfile
import time

TIMEOUT = 45
STARTUP_POLL = 0.05

SETUP = """(progn
(setq org-glance-cache--refresh-synchronously nil ownership-warnings 0)
(advice-add 'display-warning :before
            (lambda (type message &rest _)
              (when (and (eq type 'org-glance)
                         (string-match-p "newer Emacs session" message))
                (setq ownership-warnings (1+ ownership-warnings))))))"""

# Drive the production callback explicitly so the leader cannot spend the
# notice before both displaced daemons have tried their own timers.
SETTLED = """(progn
(when (gethash graph org-glance-cache--refresh-processes)
  (org-glance-test:await-cache-worker graph))
(not (or (gethash graph org-glance-cache--refresh-failed-at)
         (gethash graph org-glance-cache--refresh-cancelled-at))))"""


class Daemon:
    def __init__(self, stack, home, env, paths, name):
        self.name = name
        self.socket = home / name
        self.log = home / f"{name}.log"
        self.env = env
        output = stack.enter_context(self.log.open("w"))
        self.process = subprocess.Popen(
            ["emacs", "-Q", f"--fg-daemon={self.socket}",
             "--eval", f"(setq load-path '{paths})",
             "-l", str(Path("test/test-helpers.el").resolve()), "--eval", SETUP],
            env=env, stdout=output, stderr=subprocess.STDOUT,
        )
        stack.callback(self.stop)
        deadline = time.monotonic() + TIMEOUT
        while not self.socket.exists():
            if self.process.poll() is not None or time.monotonic() > deadline:
                raise RuntimeError(f"{name} startup failed\n{self.log.read_text()[-2000:]}")
            time.sleep(STARTUP_POLL)
        self.check(f"(and (not noninteractive) (= (emacs-pid) {self.process.pid}))")

    def check(self, expression):
        result = subprocess.run(
            ["emacsclient", "-s", str(self.socket), "-e", expression],
            env=self.env, text=True, capture_output=True, timeout=TIMEOUT,
        )
        if result.returncode or result.stdout.strip() != "t":
            raise AssertionError(
                f"{self.name} failed {expression}\n{result.stdout}{result.stderr}"
                f"\n{self.log.read_text()[-2000:]}"
            )

    def stop(self):
        if self.process.poll() is None:
            self.process.kill()
        self.process.wait(timeout=TIMEOUT)

    def quit(self):
        self.check("(progn (run-at-time 0 nil #'kill-emacs) t)")
        if self.process.wait(timeout=TIMEOUT) != 0:
            raise RuntimeError(f"{self.name} exited abnormally")

    def open(self, root):
        self.check(f"""(progn
          (setq graph (org-glance-graph {json.dumps(str(root))}))
          (when (timerp org-glance-cache--inventory-timer)
            (cancel-timer org-glance-cache--inventory-timer))
          {SETTLED})""")

    def read(self, key):
        self.check(f"""(equal "{key}" (org-glance-headline-metadata:title
                          (org-glance-cache:metadata graph "{key}")))""")

    def write(self, key, *, blocked=False):
        action = f'(org-glance-graph:add graph (org-glance-test:headline "{key}" "* {key}"))'
        if blocked:
            self.check(f"(condition-case nil (progn {action} nil) (user-error t))")
            self.check(f'(not (org-glance-graph:get-content graph "{key}"))')
        else:
            self.check(f"(progn {action} t)")
            self.read(key)

    def tick(self, *, blocked):
        self.check(f"""(progn
          (org-glance-cache--inventory-tick)
          (eq (processp (gethash graph org-glance-cache--refresh-processes))
              {'nil' if blocked else 't'}))""")
        self.check(SETTLED)
        self.check(f"""(eq (not (org-glance-graph--external-pending-p graph))
                           {'nil' if blocked else 't'})""")


def exercise(old, middle, young, root, alias):
    old.open(root)
    old.write("one")
    young.open(alias)
    middle.open(root)
    for older in (old, middle):
        older.read("one")
        older.read("one")
        older.check("(= 1 ownership-warnings)")
        older.write(f"blocked-{older.name}", blocked=True)
        older.check("(condition-case nil (progn (org-glance-cache:reconcile-inventory graph) nil) (user-error t))")
    young.write("two")
    young.check(r'''(progn (write-region "{\"id\":\"two\"}\n" nil
                                        (org-glance-graph:external-path graph) t 'silent) t)''')
    for older in (old, middle):
        older.read("two")
        older.tick(blocked=True)
        older.check("(= 1 ownership-warnings)")
    young.tick(blocked=False)
    young.stop()
    middle.write("three")
    old.write("still-blocked", blocked=True)
    old.read("three")
    middle.quit()
    old.write("four")
    old.check("(progn (org-glance-cache:reconcile-inventory graph) t)")


def main():
    paths = subprocess.check_output(
        ["eask", "exec", "emacs", "-Q", "--batch", "--eval", "(prin1 load-path)"],
        text=True, timeout=TIMEOUT,
    ).strip().splitlines()[-1]
    if not paths.startswith("("):
        raise RuntimeError(f"Unable to read Eask load path: {paths}")
    with tempfile.TemporaryDirectory(dir="/tmp") as tmp, ExitStack() as stack:
        home = Path(tmp)
        root, alias = home / "real", home / "alias"
        root.mkdir()
        alias.symlink_to(root)
        env = dict(os.environ, HOME=tmp, XDG_RUNTIME_DIR=tmp,
                   XDG_CACHE_HOME=str(home / "cache"), XDG_CONFIG_HOME=str(home / "config"),
                   XDG_STATE_HOME=str(home / "state"), GLANCE_CONFIG_FILE=str(home / "config/glance/config.json"))
        sessions = [Daemon(stack, home, env, paths, name) for name in ("old", "middle", "young")]
        exercise(*sessions, root, alias)
    print("PASS three daemons, late open, alias, warnings, write and refresh ownership, crash and normal exit")


if __name__ == "__main__":
    main()
