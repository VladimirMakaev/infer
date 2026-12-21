# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# unit_a.cpp and unit_b.cpp instantiate first_field_only on their own Record of
# an anonymous namespace: two functions, which must get one procedure each
# however the path of a unit is spelled, wherever the project is, and whichever
# project root of a workspace captures the unit.

import json
import os
import shutil
import sqlite3
import subprocess
import sys
import tempfile
from pathlib import Path

infer = sys.argv[1]
source = Path(__file__).resolve().parent


def run(*args, cwd=None):
    result = subprocess.run([infer, *map(str, args)], capture_output=True, text=True, cwd=cwd)
    assert result.returncode == 0, result.stdout + result.stderr


def capture(root, unit, output, cwd, workspace=None):
    in_workspace = ["--workspace", workspace] if workspace else []
    run("capture", "--project-root", root, *in_workspace, "-o", output,
        "--", "clang++", "-std=c++17", "-c", unit, "-o", output.parent / (output.name + ".o"),
        cwd=cwd)


def analyze(root, merged, *in_workspace):
    run("analyze", "--pulse-only", "--jobs", "1", "--project-root", root, *in_workspace,
        "-o", merged)
    issues = json.loads((merged / "report.json").read_text())
    return issues, {(issue["procedure"], issue["bug_type"]) for issue in issues}


def instantiations(directory):
    with sqlite3.connect(directory / "capture.db") as db:
        rows = db.execute(
            "SELECT proc_uid FROM procedures WHERE proc_uid LIKE 'first_field_only<%'"
            " AND cfg IS NOT NULL").fetchall()
    return {uid for (uid,) in rows}


with tempfile.TemporaryDirectory(prefix="unit-local-template-merge-") as temporary:
    temporary = Path(temporary)
    checkouts = [temporary / "checkout", temporary / "other_checkout"]
    for checkout in checkouts:
        shutil.copytree(source, checkout / "src", ignore=shutil.ignore_patterns("infer-out-*"))
    root = checkouts[0]
    os.symlink("src", root / "alias")
    captures = {
        "relative": ("src/unit_a.cpp", root),
        "absolute": (root / "src/unit_a.cpp", root),
        "symlink": ("alias/unit_a.cpp", root),
        "from_src": ("unit_a.cpp", root / "src"),
        "b": ("src/unit_b.cpp", root),
    }
    for name, (unit, cwd) in captures.items():
        capture(root, unit, temporary / name, cwd)
    capture(checkouts[1], "src/unit_a.cpp", temporary / "other_checkout_a", checkouts[1])

    unit_a = instantiations(temporary / "relative")
    unit_b = instantiations(temporary / "b")
    assert len(unit_a) == 1 and len(unit_b) == 1 and unit_a != unit_b, (unit_a, unit_b)
    for name in ["absolute", "symlink", "from_src", "other_checkout_a"]:
        assert instantiations(temporary / name) == unit_a, (name, instantiations(temporary / name))
    print("PASS: one name for unit_a's instantiation under every spelling and checkout")

    merged = temporary / "merged"
    merge = []
    for name in ["relative", "absolute", "b"]:
        merge += ["--merge-capture", temporary / name]
    run("capture", "--project-root", root, "-o", merged, *merge)
    assert instantiations(merged) == unit_a | unit_b, instantiations(merged)
    issues, actual = analyze(root, merged)
    expected = {("unwritten_field_read_a_bad", "PULSE_UNINITIALIZED_VALUE"),
                ("unwritten_field_read_b_bad", "PULSE_UNINITIALIZED_VALUE")}
    assert len(issues) == len(expected) and actual == expected, issues
    print("PASS: merged capture keeps one instantiation per unit; two genuine uninitialized reads")

    # one workspace, two project roots: the checkout and its src/ directory
    in_workspace = ["--workspace", root]
    capture(root, "src/unit_a.cpp", temporary / "workspace_root", root, workspace=root)
    capture(root / "src", "unit_a.cpp", temporary / "workspace_src", root / "src", workspace=root)
    for name in ["workspace_root", "workspace_src"]:
        assert instantiations(temporary / name) == unit_a, (name, instantiations(temporary / name))
    merged = temporary / "workspace_merged"
    run("capture", "--project-root", root, *in_workspace, "-o", merged,
        "--merge-capture", temporary / "workspace_root",
        "--merge-capture", temporary / "workspace_src")
    assert instantiations(merged) == unit_a, instantiations(merged)
    issues, actual = analyze(root, merged, *in_workspace)
    expected = {("unwritten_field_read_a_bad", "PULSE_UNINITIALIZED_VALUE")}
    assert len(issues) == 1 and actual == expected, issues
    print("PASS: unit_a from two project roots of one workspace: one definition, one issue")
