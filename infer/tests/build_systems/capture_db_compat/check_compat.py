# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Checks of capture_db_compat.

1. The results directory, captured over several runs with --continue, holds only protobuf rows that
   survive the round trip.
2. The row kept for the function dup, which a.cpp and b.cpp both define, is the same whatever the
   order of the captures and through --merge-capture.
3. A results directory of another format (here: from before the capture schema was recorded) is
   refused when opened and when merged.
4. Recapturing hello.c with --mark-unchanged-procs after the analysis (an incremental capture, as
   in incremental_analysis_invalidate_only) writes procedures rows of the analysis database
   (Procdesc.mark_if_unchanged), in protobuf, and they survive the round trip.

Usage: check_compat.py INFER CAPTURE_COMMAND RESULTS_DIR REVERSED_DIR MERGED_DIR
"""

import json
import os
import re
import shutil
import sqlite3
import subprocess
import sys

infer, capture, results, reversed_dir, merged = sys.argv[1:6]
failures = []


def check(ok, what):
    print(("ok   " if ok else "FAIL ") + what)
    if not ok:
        failures.append(what)


def run(args):
    r = subprocess.run(args, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    return r.returncode, r.stdout.decode(errors="replace")


def roundtrip(d):
    code, out = run([infer, "debug", "-o", d, "--capture-roundtrip"])
    m = re.search(r"(\d+) values checked, (\d+) stored in protobuf, \d+ procedures with caches, (\d+) failures", out)
    return code, (tuple(map(int, m.groups())) if m else None), out


def kept_dup(d):
    _, out = run([infer, "debug", "-o", d, "--procedures", "--procedures-attributes"])
    unit = re.search(r"dup.*?translation_unit[^\n]*?\b([ab])\.cpp", out, re.S)
    return unit.group(1) + ".cpp" if unit else "?"


for d in (results, reversed_dir, merged):
    code, counts, _ = roundtrip(d)
    check(code == 0 and counts is not None and counts[0] > 0 and counts[0] == counts[1] and counts[2] == 0,
          f"{d}: only protobuf, round trip without failures: {counts}")
kept = {d: kept_dup(d) for d in (results, reversed_dir, merged)}
print(f"     dup kept from: {kept}")
units = set(kept.values())
check("?" not in units and len(units) == 1, "the same row of dup is kept in both orders and through --merge-capture")

# a results directory of another format: its state lacks the capture schema
old = "infer-out-old"
shutil.rmtree(old, ignore_errors=True)
shutil.copytree(reversed_dir, old)
state_path = f"{old}/.infer_runstate.json"
state = json.load(open(state_path))
state["results_dir_format"] = re.sub(r"\ncapture_schema: \d+", "", state["results_dir_format"])
json.dump(state, open(state_path, "w"))
code, out = run([infer, "analyze", "-o", old])
check(code != 0 and "Incompatible formats" in out, f"an old-format results directory is refused when opened: exit {code}")
code, out = run(capture.split() + ["--merge-capture", os.path.abspath(old), "-o", "infer-out-merge-old"])
check(code != 0 and "Recapture it with this Infer" in out, f"an old-format results directory is refused when merged: exit {code}")

code, out = run(capture.split() + ["--mark-unchanged-procs", "-o", results, "--", "clang", "-c",
                                   "../codetoanalyze/hello.c"])
check(code == 0, f"recapture of hello.c: exit {code}")
db = sqlite3.connect(f"{results}/results.db")
analysis_rows = [a for (a,) in db.execute("SELECT proc_attributes FROM procedures")]
db.close()
check(analysis_rows and all(a[:4] == b"\0IPB" for a in analysis_rows),
      f"the analysis database's procedures rows are protobuf ({len(analysis_rows)} rows)")
code, counts, out = roundtrip(results)
check(code == 0 and counts is not None and counts[2] == 0, f"round trip after the recapture: {counts}")

print(f"{len(failures)} failure(s)")
sys.exit(1 if failures else 0)
