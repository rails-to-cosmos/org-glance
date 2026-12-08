"""Probe generation-scoped requests using synthetic named pasteboards."""

import os
from pathlib import Path
import re
import subprocess
import tempfile
import time
import uuid


SOURCE = Path(__file__).resolve().parent


def build(scratch):
    native = scratch / "native"
    library = scratch / "trace.dylib"
    sender = scratch / "sender"
    subprocess.run(["clang", "-fblocks", "-dynamiclib", "-framework",
                    "CoreFoundation", str(SOURCE / "protocol-trace.c"),
                    "-o", str(library)], check=True)
    subprocess.run(["clang", "-fblocks", "-framework", "Foundation",
                    str(SOURCE / "protocol-send.m"), "-o", str(sender)], check=True)
    source = (SOURCE / "native.m").read_text()
    target = 'printf("updated=%d\\n", [board _setExpirationDate:expiry]);'
    assert target in source
    source = source.replace("#include <stdio.h>",
                            "#include <stdio.h>\n#include <dlfcn.h>")
    source = source.replace(target,
                            'void (*replay)(double)=dlsym(RTLD_DEFAULT,"replay_expiry");'
                            ' replay(seconds); printf("replayed\\n");')
    (scratch / "native.m").write_text(source)
    subprocess.run(["clang", "-framework", "AppKit", "-framework",
                    "ApplicationServices", str(scratch / "native.m"),
                    "-o", str(native)], check=True)
    return native, library, sender


def run(scratch, native, library, sender, operation, scenario):
    name = "org.glance.probe." + str(uuid.uuid4())
    holder = subprocess.Popen([native, name, "hold", "0"], stdin=subprocess.PIPE,
                              stdout=subprocess.PIPE, text=True)
    holder.stdout.readline()
    owner = None
    try:
        with (scratch / "trace.txt").open("w+") as log:
            owner = subprocess.Popen(
                [native, name, "publisher", "20"], stdin=subprocess.PIPE,
                stdout=subprocess.PIPE, stderr=log, text=True,
                env=dict(os.environ, DYLD_INSERT_LIBRARIES=str(library)))
            assert owner.stdout.readline().strip() == "ready glance-synthetic"

            def read():
                return subprocess.check_output([native, name, "read", "0"],
                                               text=True, timeout=5).strip()

            assert read() == "glance-synthetic"
            trace = (scratch / "trace.txt").read_text()
            block = trace.split('contents = "com.apple.pboard.set-expiration-date"')[1]
            token = re.search(r"<uuid:.*?> ([0-9A-F-]+)", block).group(1)
            generation = re.search(r'"com.apple.pboard.generation" =>.*?: (\d+)',
                                   block).group(1)
            change = re.search(r'"com.apple.pboard.change" =>.*?: (\d+)',
                               block).group(1)
            if scenario in ("dead", "replacement"):
                owner.kill()
                owner.wait(timeout=5)
            if scenario == "replacement":
                subprocess.run([native, name, "replace", "0"], check=True, timeout=5)
            if scenario == "original-connection":
                owner.stdin.write("0.1\n")
                owner.stdin.flush()
                assert owner.stdout.readline().strip() == "replayed"
                time.sleep(1)
            else:
                subprocess.run([sender, name, token, generation, change, operation],
                               check=True, stdout=subprocess.DEVNULL, timeout=5)
            observed = read()
            expected = "replacement" if scenario == "replacement" else "glance-synthetic"
            assert observed == expected, (operation, scenario, observed)
            print(operation, scenario, "retained", observed, flush=True)
    finally:
        if owner is not None and owner.poll() is None:
            owner.kill()
            owner.wait(timeout=5)
        holder.stdin.write("\n")
        holder.stdin.flush()
        holder.wait(timeout=5)


with tempfile.TemporaryDirectory(prefix="og-pboard-protocol-") as temporary:
    scratch = Path(temporary)
    executables = build(scratch)
    run(scratch, *executables, "expiry", "original-connection")
    for operation in ("expiry", "register-empty"):
        for scenario in ("alive", "dead", "replacement"):
            run(scratch, *executables, operation, scenario)
