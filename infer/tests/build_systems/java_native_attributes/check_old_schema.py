# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Usage: check_old_schema.py INFER_BIN
# A capture whose procedures table lacks the columns of this version is refused, with a user error
# naming it, by --merge-capture, --extract-capture-from and --complete-capture-from.

import shutil
import sqlite3
import subprocess
import sys
from pathlib import Path

infer = sys.argv[1]
old = Path("infer-out-old-schema").resolve()
shutil.rmtree(old, ignore_errors=True)
shutil.copytree("infer-out-lib", old)
db = sqlite3.connect(old / "capture.db")
db.executescript(
    """
    CREATE TABLE old_procedures (proc_uid TEXT PRIMARY KEY NOT NULL,
      proc_attributes BLOB NOT NULL, cfg BLOB, callees BLOB NOT NULL);
    INSERT INTO old_procedures SELECT proc_uid, proc_attributes, cfg, callees FROM procedures;
    DROP TABLE procedures;
    ALTER TABLE old_procedures RENAME TO procedures;
    """
)
db.close()


def fresh(name):
    path = Path(name)
    shutil.rmtree(path, ignore_errors=True)
    shutil.copytree("infer-out-app", path)
    return str(path)


Path("old-schema-files.txt").write_text("NativeMethods.java\n")
complete = fresh("infer-out-old-schema-complete")
for name in ("missing-procedures", "missing-source-files"):
    (Path(complete) / name).write_text("")
commands = {
    "merge": [infer, "capture", "--project-root", ".", "-o", "infer-out-old-schema-merged",
              "--merge-capture", str(old)],
    "extract": [infer, "debug", "--source-files", "--extract-capture-from", str(old),
                "--changed-files-index", "old-schema-files.txt", "-o",
                fresh("infer-out-old-schema-extract")],
    "complete": [infer, "debug", "--source-files", "--complete-capture-from", str(old), "-o",
                 complete],
}
for name, command in commands.items():
    run = subprocess.run(command, capture_output=True, text=True)
    output = run.stdout + run.stderr
    assert run.returncode == 1, (name, run.returncode, output[-2000:])
    assert f"{old}/capture.db was written by a different version of infer" in output, (
        name,
        output[-2000:],
    )
print(f"PASS: {len(commands)} commands refuse a capture of another version, naming it")
