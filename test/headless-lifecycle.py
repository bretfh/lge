"""Run with python3 test/headless-lifecycle.py, without a game server."""
import os
from pathlib import Path
import subprocess
import tempfile
import time
import urllib.request


def until(check):
    for _ in range(200):
        if check():
            return
        time.sleep(.05)
    raise AssertionError("timed out waiting for browser")


def exercise(tmp, keep=False, benchmark=False):
    profile = tmp / "saved profile"
    external = tmp / "unrelated"
    external.write_text("sentinel")
    env = dict(os.environ, TMPDIR=str(tmp), LGE_BROWSER_BENCHMARK=str(int(benchmark)))
    cmd = ["bash", str(Path(__file__).with_name("headless.sh")),
           str(profile) if keep else "", env.get("CHROME", "google-chrome"),
           "--headless=new", "--no-sandbox", "--remote-debugging-port=0",
           "--use-angle=swiftshader", "--enable-unsafe-swiftshader", "about:blank"]
    proc = subprocess.Popen(cmd, stdin=subprocess.PIPE, env=env)
    try:
        until(lambda: list(tmp.glob("lge-headless.*")))
        scratch, = tmp.glob("lge-headless.*")
        userdir = profile if keep else scratch / "profile"
        portfile = userdir / "DevToolsActivePort"
        until(lambda: portfile.exists() and portfile.stat().st_size)
        port = int(portfile.read_text().splitlines()[0])
        with urllib.request.urlopen(f"http://127.0.0.1:{port}/json/version", timeout=3) as res:
            assert res.status == 200
        (scratch / "link").symlink_to(external)
        child = int(Path(f"/proc/{proc.pid}/task/{proc.pid}/children").read_text().split()[0])
        allowed = os.sched_getaffinity(0)
        actual = os.sched_getaffinity(child)
        assert actual == (allowed if benchmark else set(sorted(allowed)[:4])), actual
        if not benchmark:
            assert os.getpriority(os.PRIO_PROCESS, child) >= 10
        if keep:
            # Simulate an independent close while the owner is still alive.
            (profile / "marker").write_text("keep")
            os.kill(child, 15)
        else:
            # Identical pipe EOF on normal completion and a hard Lisp exit.
            proc.stdin.close()
        assert proc.wait(timeout=8) == 0
        assert not scratch.exists()
        assert external.read_text() == "sentinel"
        if keep:
            assert (profile / "marker").read_text() == "keep"
        print("PASS", "persistent" if keep else "temporary", "CPUs", len(actual))
    finally:
        proc.stdin.close()
        proc.wait(timeout=8)


if __name__ == "__main__":
    with tempfile.TemporaryDirectory(prefix="lge headless test ") as directory:
        exercise(Path(directory))
        exercise(Path(directory), keep=True, benchmark=True)
