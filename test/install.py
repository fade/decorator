"""Exercise user and staged system installs without touching real prefixes."""
import os
from pathlib import Path
import subprocess
import tempfile

root = Path(__file__).resolve().parent.parent
with tempfile.TemporaryDirectory(prefix=".decorator-install-", dir=root) as tmp:
    base = Path(tmp)
    home = base / "home"
    home.mkdir()
    prefix = home / ".local"
    stage = base / "stage"
    env = dict(os.environ, HOME=str(home), XDG_DATA_HOME=str(base / "data"),
               XDG_CONFIG_HOME=str(base / "config"))
    for variable in ("MAKEFLAGS", "MFLAGS", "MAKELEVEL"):
        env.pop(variable, None)

    def make(*args):
        subprocess.run(["make", "--no-print-directory", *args], cwd=root, env=env,
                       check=True, text=True, capture_output=True, timeout=60)

    make("install-user", f"PREFIX={prefix}")
    executable = prefix / "bin/decorator"
    assert executable.is_file() and os.access(executable, os.X_OK)
    assert (prefix / "share/doc/decorator/docs/index.org").is_file()
    subprocess.run([str(executable), "--index-status"], env=env, check=True,
                   text=True, capture_output=True, timeout=20)
    assert (base / "data/decorator/images.sqlite3").is_file()
    assert (base / "data/decorator/wallpapers").is_dir()
    subprocess.run([str(executable), "--interactive"], env=env, input="3\n4\n",
                   check=True, text=True, capture_output=True, timeout=20)
    assert (base / "config/decorator/config.json").is_file()
    fallback_env = dict(env, XDG_CONFIG_HOME="relative", XDG_DATA_HOME="relative")
    subprocess.run([str(executable), "--interactive"], env=fallback_env, input="3\n4\n",
                   check=True, text=True, capture_output=True, timeout=20)
    assert (home / ".config/decorator/config.json").is_file()
    subprocess.run([str(executable), "--index-status"], env=fallback_env,
                   check=True, text=True, capture_output=True, timeout=20)
    assert (home / ".local/share/decorator/images.sqlite3").is_file()
    assert (home / ".local/share/decorator/wallpapers").is_dir()
    make("uninstall-user", f"PREFIX={prefix}")
    assert not executable.exists()
    assert (base / "data/decorator/images.sqlite3").exists()
    assert (base / "config/decorator/config.json").exists()

    make("install-system", f"DESTDIR={stage}", "SYSTEM_PREFIX=/usr/local")
    system_bin = stage / "usr/local/bin/decorator"
    assert system_bin.is_file() and os.access(system_bin, os.X_OK)
    assert (stage / "usr/local/share/doc/decorator/docs/index.org").is_file()
    subprocess.run([str(system_bin), "--version"], env=env, check=True,
                   text=True, capture_output=True, timeout=20)
    make("uninstall-system", f"DESTDIR={stage}", "SYSTEM_PREFIX=/usr/local")
    assert not system_bin.exists()
    assert (base / "data/decorator/images.sqlite3").exists()

    # Preserve the pre-XDG default for users with an existing collection.
    legacy = home / "Desktop_pics"
    legacy.mkdir()
    result = subprocess.run([str(root / "decorator"), "--index-status"], env=env,
                            check=True, text=True, capture_output=True, timeout=20)
    assert str(legacy) in result.stdout
    print("User and staged system installation checks passed.")
