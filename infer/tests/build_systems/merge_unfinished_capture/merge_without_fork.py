#!/usr/bin/env python3
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Check that merged captures are checked by the run that merges them, not by its workers.

Without fork, each analysis worker is a new infer process started with the options of the run
and --run-as-child, but without the build command that decides which root relative capture paths
are under. Workers import nothing, so a worker leaves the inputs alone: given an older or a missing
capture, it starts as usual. The run that merges still refuses an older capture, and a run whose
workers are not forked imports and reports exactly as one whose workers are.
"""

import json
import os
import shutil
import sqlite3
import subprocess
import sys
import tempfile
from pathlib import Path


def set_user_version(capture: Path, version: int) -> None:
    # closing the connection checkpoints the write into the database file itself
    db = sqlite3.connect(capture / "capture.db")
    try:
        db.execute(f"PRAGMA user_version={version}")
        db.commit()
    finally:
        db.close()


def run(*command, env=None):
    result = subprocess.run(list(map(str, command)), capture_output=True, text=True, env=env,
                            stdin=subprocess.DEVNULL, timeout=600)
    return result.returncode, result.stdout + result.stderr


def issues(output: Path):
    report = output / "report.json"
    if not report.exists():
        return None
    rows = json.loads(report.read_text())
    return sorted((row["bug_type"], row["procedure"], row["file"], row["line"]) for row in rows)


def fail(message: str) -> int:
    print(message, file=sys.stderr)
    return 1


def main(infer: str, project_root: str, capture: str) -> int:
    capture = Path(capture).resolve()
    with tempfile.TemporaryDirectory(prefix="merge-without-fork-") as temporary:
        root = Path(temporary)
        older = root / "older"
        shutil.copytree(capture, older)
        set_user_version(older, 0)
        # a worker as the run starts it: in the environment of the run, which names the directory
        # infer was started in, and with no orders to read, so it stops once it is set up
        worker_env = dict(os.environ, INFER_CWD=os.getcwd())
        worker_env.pop("INFER_ARGS", None)
        for label, merged in [("older", older), ("missing", root / "missing")]:
            output = root / f"worker-{label}"
            _code, log = run(infer, "run", "--run-as-child", "0", "--project-root", project_root,
                             "--merge-capture", merged, "-o", output, env=worker_env)
            if "Incompatible formats" in log or "cannot read" in log or not output.is_dir():
                return fail(f"a worker checked the {label} capture it was given:\n{log}")
        output = root / "refused"
        code, log = run(infer, "run", "--pulse-only", "--project-root", project_root,
                        "--merge-capture", older, "-o", output)
        if code == 0 or "Incompatible formats" not in log or issues(output) is not None:
            return fail(f"the run did not refuse the older capture:\n{log}")
        reports = {}
        for label, options in [("with fork", []), ("without fork", ["--no-unix-fork"])]:
            output = root / label.replace(" ", "-")
            code, log = run(infer, "run", *options, "--jobs", "2", "--pulse-only", "--project-root",
                            project_root, "--merge-capture", capture, "-o", output)
            reports[label] = issues(output)
            if code != 0 or reports[label] is None:
                return fail(f"{label}: the run failed:\n{log}")
        if not any(row[:2] == ("NULLPTR_DEREFERENCE", "call_into_the_unfinished_capture_bad")
                   for row in reports["with fork"]):
            return fail(f"the merged capture was not analysed: {reports['with fork']}")
        if reports["without fork"] != reports["with fork"]:
            return fail(f"the run without fork reported {reports['without fork']}, "
                        f"with fork {reports['with fork']}")
    return 0


if __name__ == "__main__":
    sys.exit(main(*sys.argv[1:]))
