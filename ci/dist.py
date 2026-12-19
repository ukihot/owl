#!/usr/bin/env python3
"""owl・hushway・shittaka を同じフォルダへ集める。

owl は同伴実行ファイルを「環境変数、なければ owl と同じフォルダ」で探す
（設計書 09-process-ipc）。単体で owl だけ置くと explore と同期が使えないため、
配布・持ち出しはこの dist/ ごと行う。
"""

import shutil
import stat
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
EXE = ".exe" if sys.platform == "win32" else ""


def owl_binary() -> Path:
    out = subprocess.run(
        ["cabal", "list-bin", "exe:owl"],
        cwd=ROOT,
        check=True,
        capture_output=True,
        text=True,
    )
    return Path(out.stdout.strip())


def main() -> int:
    out_dir = ROOT / "dist"
    sources = {
        "owl": owl_binary(),
        "hushway": ROOT / "crates" / "target" / "release" / f"hushway{EXE}",
        "shittaka": ROOT / "crates" / "target" / "release" / f"shittaka{EXE}",
    }
    missing = [str(p) for p in sources.values() if not p.is_file()]
    if missing:
        print("見つからない実行ファイル（先に just dist のビルドを通す）:", file=sys.stderr)
        for path in missing:
            print(f"  {path}", file=sys.stderr)
        return 1
    out_dir.mkdir(exist_ok=True)
    for name, source in sources.items():
        target = out_dir / f"{name}{EXE}"
        shutil.copyfile(source, target)
        target.chmod(target.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
        print(target)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
