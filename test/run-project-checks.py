"""Check project/UI consolidation in disposable native Emacs sessions."""
import argparse
import json
import os
from pathlib import Path
import runpy
import shutil
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--emacs", default="emacs-xwidgets")
    parser.add_argument("--gui", action="store_true", help="Use a private graphical Emacs instead of a terminal")
    args = parser.parse_args()
    repo = Path(__file__).resolve().parent.parent
    runner = runpy.run_path(str(repo / "test/run-reliability-checks.py"))
    root = Path(tempfile.mkdtemp(prefix="awc-project-native-", dir="/tmp"))
    config = root / "config"
    config.mkdir()
    for name in ("site-elisp", "straight"):
        (config / name).symlink_to(repo / name, target_is_directory=True)
    shutil.copyfile(repo / "init.el", config / "init.el")
    first, rest = (repo / "early-init.el").read_text().split("\n", 1)
    probe = json.dumps(str(repo / "test/reliability-startup-check.el"))
    (config / "early-init.el").write_text(first + f"\n(load {probe} nil t)\n" + rest)
    acceptance = json.dumps(str(repo / "test/project-startup-check.el"))
    env = dict(os.environ, TERM="xterm-256color", AWC_RELIABILITY_ROOT=str(root),
               XDG_CACHE_HOME=str(root / "cache"))
    command = [args.emacs, *([] if args.gui else ["-nw"]),
               "--init-directory", str(config), "--no-splash", "--eval",
               f"(add-hook 'emacs-startup-hook (lambda () (load {acceptance} nil t)) t)"]
    print(f"Disposable configuration and retained evidence: {root}", flush=True)
    try:
        elapsed = runner["run"](command, env, root / "startup.log", terminal=not args.gui, timeout=90)
    finally:
        result = root / "result.txt"
        if result.exists():
            print(result.read_text(), flush=True)
    print(f"Elapsed: {elapsed}s", flush=True)


if __name__ == "__main__":
    main()
