#!/usr/bin/env python3
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Check that a merge refuses a capture made with another version of the marshalled data.

A capture records that version as the user_version of its database. Merging a capture made with
another version used to copy its type environments into the merged results directory, where the
analysis misread them. The script gives a copy of a capture an older version, the one of an infer
that recorded none, and a newer one, and checks that the merge then stops with the incompatible
format message before anything is merged.
"""

import shutil
import sqlite3
import subprocess
import sys
import tempfile
from pathlib import Path


def user_version(capture: Path, version=None) -> int:
    with sqlite3.connect(capture / "capture.db") as db:
        if version is not None:
            db.execute(f"PRAGMA user_version={version}")
        return db.execute("PRAGMA user_version").fetchone()[0]


def merged_rows(results_dir: Path) -> int:
    database = results_dir / "capture.db"
    if not database.exists():
        return 0
    with sqlite3.connect(database) as db:
        return sum(
            db.execute(f"SELECT count(*) FROM {table}").fetchone()[0]
            for table in ("source_files", "procedures")
        )


def main(infer: str, project_root: str, capture: str) -> int:
    current = user_version(Path(capture))
    if current == 0:
        print(f"{capture}: the capture records no data version", file=sys.stderr)
        return 1
    with tempfile.TemporaryDirectory(prefix="merge-other-version-") as temporary:
        for label, version in [("older", 0), ("newer", current + 1)]:
            other = Path(temporary) / label
            shutil.copytree(capture, other)
            user_version(other, version)
            merged = Path(temporary) / f"merged-{label}"
            result = subprocess.run(
                [infer, "capture", "--project-root", project_root, "-o", str(merged),
                 "--merge-capture", str(Path(capture).resolve()), "--merge-capture", str(other)],
                capture_output=True, text=True)
            output = result.stdout + result.stderr
            if result.returncode == 0 or "Incompatible formats" not in output:
                print(f"{label}: the merge was not refused:\n{output}", file=sys.stderr)
                return 1
            if merged_rows(merged) != 0:
                print(f"{label}: the merge was refused after merging", file=sys.stderr)
                return 1
    return 0


if __name__ == "__main__":
    sys.exit(main(*sys.argv[1:]))
