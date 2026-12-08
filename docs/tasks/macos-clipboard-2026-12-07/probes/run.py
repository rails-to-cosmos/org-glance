"""Measure server expiry and process ownership on fresh named pasteboards."""
from contextlib import contextmanager, ExitStack
from pathlib import Path
import platform
import plistlib
import subprocess
import tempfile
import time
import uuid

SOURCE = Path(__file__).resolve().parent


def build(work):
    sdk = subprocess.check_output(["xcrun", "--show-sdk-path"], text=True).strip()
    native = work / "native"
    subprocess.run(["xcrun", "clang", "-fobjc-arc", "-framework", "AppKit",
                    "-framework", "ApplicationServices", SOURCE / "native.m",
                    "-o", native], check=True)
    bundle = work / "ExpiryProbe.app"
    binary = bundle / "Contents/MacOS/ExpiryProbe"
    binary.parent.mkdir(parents=True)
    with (bundle / "Contents/Info.plist").open("wb") as file:
        plistlib.dump({"CFBundleExecutable": binary.name, "CFBundlePackageType": "APPL",
                       "CFBundleIdentifier": "org.glance.research.expiry",
                       "CFBundleName": "ExpiryProbe", "CFBundleVersion": "1"}, file)
    subprocess.run(["xcrun", "clang", "-target", f"{platform.machine()}-apple-ios14.0-macabi",
                    "-isysroot", sdk, "-F" + sdk + "/System/iOSSupport/System/Library/Frameworks",
                    "-fobjc-arc", "-framework", "UIKit", "-framework", "Foundation",
                    SOURCE / "catalyst.m", "-o", binary], check=True)
    subprocess.run(["codesign", "--force", "--sign", "-", bundle], check=True)
    return native, binary


@contextmanager
def process(binary, board, op, value=0):
    with subprocess.Popen([binary, board, op, str(value)], stdin=subprocess.PIPE,
                          stdout=subprocess.PIPE, text=True) as child:
        try:
            if not child.stdout.readline():
                raise RuntimeError(f"{op} exited during startup: {child.wait()}")
            yield child
        finally:
            if child.poll() is None:
                child.stdin.close()
                child.wait(timeout=5)


def observe(binary, board, op="read"):
    return subprocess.check_output([binary, board, op, "0"], text=True).strip()


def expiry(native, source, op, scenario, ttl):
    name = "org.glance.probe." + str(uuid.uuid4())
    with ExitStack() as stack:
        stack.enter_context(process(native, name, "hold"))
        writer = stack.enter_context(process(source, name, op, ttl))
        before = observe(native, name)
        if before != "glance-synthetic":
            raise RuntimeError(f"{op} publication failed: {before}")
        target = writer
        if scenario.startswith("guardian"):
            target = stack.enter_context(process(native, name, "guardian"))
        if "kill" in scenario:
            writer.kill()
            writer.wait()
        if "replace" in scenario:
            observe(native, name, "replace")
        result = ""
        if "shorten" in scenario or "extend" in scenario:
            target.stdin.write("10\n" if "extend" in scenario else ".1\n")
            target.stdin.flush()
            result = target.stdout.readline().strip()
        after = observe(native, name)
        time.sleep(.65 if "shorten" in scenario else ttl + (4 if op == "catalyst" else .4))
        print(op, scenario, result, f"before={before} immediate={after}",
              f"after-wait={observe(native, name)}", flush=True)


def main():
    with tempfile.TemporaryDirectory() as temporary:
        native, catalyst = build(Path(temporary))
        for scenario in ("kill", "kill-replace", "extend", "extend-replace"):
            expiry(native, native, "publisher", scenario, 2)
        for scenario in ("shorten", "guardian-shorten", "guardian-kill-shorten",
                         "guardian-kill-replace-shorten"):
            expiry(native, native, "publisher", scenario, 20)
        expiry(native, catalyst, "catalyst", "kill", 3)
        for flags in (0, 1, 2, 4, 8, 14):
            name = "org.glance.probe." + str(uuid.uuid4())
            with process(native, name, "hold"), process(native, name, "core-owner", flags) as owner:
                owner.kill()
                owner.wait()
                print(f"Core flags={flags}", observe(native, name, "core-write"),
                      f"peer={observe(native, name)}", flush=True)


if __name__ == "__main__":
    main()
