"""Offline executable checks for XDG storage, reconciliation and SQLite locking."""
import os
import re
from pathlib import Path
import sqlite3
import subprocess
import tempfile
import time

executable = Path(__file__).resolve().parent.parent / "decorator"
short_version = subprocess.run([str(executable), "-v"], text=True, capture_output=True,
                               check=True, timeout=20).stdout
long_version = subprocess.run([str(executable), "--version"], text=True, capture_output=True,
                              check=True, timeout=20).stdout
assert short_version == long_version
assert re.search(r"^decorator \S+$", short_version, re.MULTILINE)
assert re.search(r"^SBCL: \S+", short_version, re.MULTILINE)
assert re.search(r"^Git: (?:[0-9a-f]{40,64}(?:-dirty)?|unknown)$", short_version, re.MULTILINE)
assert re.search(r"^Built: \d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}Z$", short_version, re.MULTILINE)

with tempfile.TemporaryDirectory(prefix="decorator-cli-index-") as tmp:
    base = Path(tmp)
    root = base / "pictures"
    (root / "date").mkdir(parents=True)
    (root / "date" / "a.jpg").write_bytes(b"first")
    database = base / "data" / "decorator" / "images.sqlite3"
    env = dict(os.environ, XDG_DATA_HOME=str(base / "data"))
    command = [str(executable), "--config", str(base / "missing.json"),
               "--directory", str(root)]

    def run(option):
        return subprocess.run(command + [option], env=env, text=True,
                              capture_output=True, check=True, timeout=20).stdout

    assert "hashed 1" in run("--index-sync")
    assert database.is_file()
    assert "hashed 0" in run("--index-sync")
    assert "Indexed files: 1" in run("--index-status")
    assert "hashed 1" in run("--index-rebuild")
    alternate = base / "alternate.sqlite3"
    override = subprocess.run(command + ["--database", str(alternate), "--index-sync"],
                              env=env, text=True, capture_output=True, check=True, timeout=20)
    assert alternate.is_file() and "hashed 1" in override.stdout
    # The default data location rejects a relative XDG_DATA_HOME.
    fallback_home = base / "fallback-home"
    fallback_home.mkdir()
    fallback_env = dict(env, HOME=str(fallback_home), XDG_DATA_HOME="relative")
    subprocess.run(command + ["--index-status"], env=fallback_env, text=True,
                   capture_output=True, check=True, timeout=20)
    assert (fallback_home / ".local/share/decorator/images.sqlite3").is_file()
    with sqlite3.connect(database) as conn:
        conn.execute("BEGIN IMMEDIATE")
        process = subprocess.Popen(command + ["--index-sync"], env=env,
                                   stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                   text=True)
        try:
            time.sleep(1)
            assert process.poll() is None, "second writer failed to wait"
            conn.rollback()
            stdout, stderr = process.communicate(timeout=10)
            assert process.returncode == 0, (stdout, stderr)
        finally:
            if process.poll() is None:
                process.kill()
                process.wait()
    print("Executable index and locking checks passed.")
