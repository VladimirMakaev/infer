# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# What each translation unit declares about nullability is recorded beside the procedures of the
# capture. These checks follow it through the capture manipulations: capturing a file again, with
# --continue and with --continue --merge-capture, replaces what the file declared before; a capture
# made before the record existed can still be merged and extracted; and completing a capture with
# nothing but such declarations counts as a change.

import json
import sqlite3
import subprocess
import sys
import tempfile
from pathlib import Path

infer = sys.argv[1]
ANALYZE = ["--pulse-only", "--pulse-nullability-annotations", "--jobs", "1",
           "--pulse-report-issues-for-tests", "--no-pulse-force-continue"]

ANNOTATED = "void accepts(int * _Nonnull p);\nvoid caller_bad(void) { accepts(0); }\n"
# a longer parameter name makes this declaration the one kept in the procedures table
UNANNOTATED = ("void accepts(int *a_parameter_name_long_enough_to_be_the_larger_declaration);\n"
               "void caller_ok(void) { accepts(0); }\n")
OTHER = "void accepts(int *p);\nvoid other_bad(void) { accepts(0); }\n"


def c_file(root, stem):
    return root / (stem + ".c")


def run(root, *args):
    result = subprocess.run([infer, *map(str, args)], cwd=root, capture_output=True, text=True)
    assert result.returncode == 0, (args, result.stdout + result.stderr)
    return result.stdout


def capture(root, out, source, *extra):
    run(root, "capture", "--project-root", root, "-o", out, *extra, "--", "clang", "-c", source)


def reported(root, out):
    run(root, "analyze", "--project-root", root, "-o", out, *ANALYZE)
    issues = json.loads((root / out / "report.json").read_text())
    return {(issue["procedure"], issue["bug_type"]) for issue in issues}


def declared(root, out):
    with sqlite3.connect(root / out / "capture.db") as db:
        return db.execute("SELECT proc_uid, nullability FROM declared_nullability").fetchall()


with tempfile.TemporaryDirectory(prefix="declared-nullability-") as temporary:
    root = Path(temporary)

    # capturing a file again replaces what it declared, here by nothing
    driver = c_file(root, "driver")
    driver.write_text(ANNOTATED)
    capture(root, "direct", driver)
    driver.write_text(UNANNOTATED)
    capture(root, "direct", driver, "--continue")
    assert declared(root, "direct") == [], declared(root, "direct")
    assert ("caller_ok", "NULL_ARGUMENT") not in reported(root, "direct")
    print("PASS capture --continue replaces the declarations of a captured file")

    driver.write_text(ANNOTATED)
    capture(root, "merged", driver)
    driver.write_text(UNANNOTATED)
    capture(root, "shard", driver)
    run(root, "capture", "--project-root", root, "-o", "merged", "--continue",
        "--merge-capture", root / "shard")
    assert declared(root, "merged") == [], declared(root, "merged")
    assert ("caller_ok", "NULL_ARGUMENT") not in reported(root, "merged")
    print("PASS capture --continue --merge-capture replaces the declarations of a merged file")

    # a capture without the record, as made before it existed
    annotated = c_file(root, "annotated")
    annotated.write_text(ANNOTATED)
    capture(root, "legacy", annotated)
    with sqlite3.connect(root / "legacy" / "capture.db") as db:
        db.execute("DROP TABLE declared_nullability")
    run(root, "capture", "--project-root", root, "-o", "from-legacy", "--merge-capture",
        root / "legacy")
    assert ("caller_bad", "NULL_ARGUMENT") in reported(root, "from-legacy")
    (root / "files.index").write_text(annotated.name + "\n")
    run(root, "debug", "--project-root", root, "-o", "extracted", "--source-files",
        "--extract-capture-from", root / "legacy", "--changed-files-index", root / "files.index")
    print("PASS a capture without declared nullability merges and extracts")

    # completing a capture with nothing but declarations is a change
    capture(root, "annotations", annotated)
    other = c_file(root, "other")
    other.write_text(OTHER)
    capture(root, "dest", other)
    for missing in ["missing-procedures", "missing-source-files"]:
        (root / "dest" / missing).write_text("")
    output = run(root, "debug", "--project-root", root, "-o", "dest", "--source-files",
                 "--complete-capture-from", root / "annotations").strip()
    assert output != "UNMODIFIED", output
    assert ("other_bad", "NULL_ARGUMENT") in reported(root, "dest")
    print("PASS completing a capture with declarations alone reports a change")
