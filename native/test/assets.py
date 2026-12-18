"""Compare each embedded byte vector to what the SBCL exporter wrote."""
import pathlib
import subprocess
import sys

game, dist, game_dir = sys.argv[1:]
out = pathlib.Path("output/miser").resolve()
binary = pathlib.Path(dist).resolve() / (game + "-guix")
directory = out / "offline/empty"


def run(*args, check=True):
    return subprocess.run([binary, *args], cwd=directory, capture_output=True, check=check)


listing = run("--assets").stdout.decode().splitlines()
seen = {}
with (out / "offline" / game / "game.assets").open("rb") as data:
    for row in listing:
        digest, size, mime, name = row.split("\t")
        size = int(size)
        actual = run("--asset", name).stdout
        if digest not in seen:
            seen[digest] = data.read(size)
        assert len(actual) == size and actual == seen[digest], name
    assert not data.read(1)
assert run("--asset", "missing/resource", check=False).returncode == 2
if game_dir == "examples/flock":
    assert run("--asset", "flock/formation").stdout == pathlib.Path("examples/flock/formation.txt").read_bytes()
if game_dir == "native/test/bundle":
    assert len(seen) == len(listing) - 1
print(f"PASS {game} verified {len(listing)} resources in {len(seen)} unique bodies")
