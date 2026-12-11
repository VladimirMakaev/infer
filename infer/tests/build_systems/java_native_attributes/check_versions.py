# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Usage: check_versions.py RECAPTURE_DUMP
# Checks the results directories infer-out-* that the Makefile makes for two versions of one method
# in two targets, merged in both orders, and for a file captured again and merged with --continue.

import json
import re
import sqlite3
import sys
from pathlib import Path

# (method, the two targets, client class, its control) -- the targets disagree on the method's
# declaration, and in each case one of the two versions is a source of taint
SCENARIOS = [
    ("Versioned.read()", ["declared", "client"], "VersionClient", "taintControlBad"),
    ("Reversed.read()", ["own", "elsewhere"], "ReversedClient", "controlBad"),
]


def attributes(results_dir, method):
    db = sqlite3.connect(f"file:{results_dir}/capture.db?mode=ro", uri=True)
    rows = db.execute(
        "SELECT proc_attributes FROM procedures WHERE proc_uid LIKE ?", (f"%.{method}%",)
    ).fetchall()
    assert len(rows) <= 1, (results_dir, method, len(rows))
    return rows[0][0] if rows else None


def issues(results_dir):
    report = json.loads(Path(f"{results_dir}/report.json").read_text())
    return sorted(
        (i["bug_type"], i["procedure"].split("(")[0].split(".")[-1]) for i in report
    )


for method, targets, client, control in SCENARIOS:
    rows = [attributes(f"infer-out-{t}", method) for t in targets]
    assert all(rows), (method, targets)
    # the two targets' rows describe different versions: the merge keeps the row it kept before
    # declarations were compared, the one with the greatest attributes, in either order
    kept = max(rows)
    for order in (targets, targets[::-1]):
        merged = f"infer-out-versions-{'-'.join(order)}"
        assert attributes(merged, method) == kept, (merged, method)
        expected = [("TAINT_ERROR", control)]
        if b"SourceMarker" in kept:
            expected.append(("TAINT_ERROR", "variantBad"))
        assert issues(merged) == sorted(expected), (merged, issues(merged), expected)

# the second capture of Recaptured.java replaced the first one
blocks = re.split(r"(?m)(?=^\S)", Path(sys.argv[1]).read_text())
recaptured = [b for b in blocks if b and ".Recaptured.recaptured()" in b.splitlines()[0]]
assert len(recaptured) == 1 and "firstLocal" not in recaptured[0], recaptured
assert issues("infer-out-recapture") == [("NULLPTR_DEREFERENCE", "recapturedBad")]
print(f"PASS: {len(SCENARIOS)} pairs of versions merged both ways, and the recaptured file")
