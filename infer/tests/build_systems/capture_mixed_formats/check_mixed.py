# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Checks of capture_mixed_formats.

1. The results directory holds rows of both formats, and every value survives the round trip.
2. The row kept for the function dup, which a.cpp (captured in Marshal) and b.cpp (in protobuf)
   both define, is the same whatever the order of the captures and through --merge-capture.
3. After the analysis, recapturing hello.c (in protobuf, --continue) leaves the procedure rows of
   the analysis database in Marshal.

Usage: check_mixed.py INFER CAPTURE_COMMAND RESULTS_DIR REVERSED_DIR MERGED_DIR
"""

import re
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
    return code, (tuple(map(int, m.groups())) if m else None)


def kept_dup(d):
    """the format of the attributes row of dup, and the translation unit it was captured from"""
    db = sqlite3.connect(f"{d}/capture.db")
    rows = [a for uid, a in db.execute("SELECT proc_uid, proc_attributes FROM procedures") if "dup" in uid]
    db.close()
    _, out = run([infer, "debug", "-o", d, "--procedures", "--procedures-attributes"])
    unit = re.search(r"dup.*?translation_unit[^\n]*?\b([ab])\.cpp", out, re.S)
    fmt = "protobuf" if len(rows) == 1 and rows[0][:4] == b"\0IPB" else "marshal" if len(rows) == 1 else f"{len(rows)} rows"
    return fmt, unit.group(1) + ".cpp" if unit else "?"


code, counts = roundtrip(results)
check(code == 0 and counts is not None and counts[2] == 0 and 0 < counts[1] < counts[0],
      f"both formats in one results directory, round trip without failures: {counts}")
for d in (reversed_dir, merged):
    code, counts = roundtrip(d)
    check(code == 0 and counts is not None and counts[2] == 0, f"{d}: round trip without failures: {counts}")
kept = {d: kept_dup(d) for d in (results, reversed_dir, merged)}
for d, (fmt, unit) in kept.items():
    print(f"     {d}: dup kept from {unit}, stored in {fmt}")
units = {u for _, u in kept.values()}
check("?" not in units and len(units) == 1,
      "the same row of dup is kept in both orders and through --merge-capture")

code, out = run(capture.split() + ["--continue", "--capture-format", "protobuf", "-o", results, "--", "clang", "-c",
                                   "../codetoanalyze/hello.c"])
check(code == 0, f"recapture of hello.c: exit {code}")
db = sqlite3.connect(f"{results}/results.db")
analysis_rows = [a for (a,) in db.execute("SELECT proc_attributes FROM procedures")]
db.close()
check(all(a[:4] != b"\0IPB" for a in analysis_rows),
      f"the analysis database keeps Marshal ({len(analysis_rows)} procedure rows)")

print(f"{len(failures)} failure(s)")
sys.exit(1 if failures else 0)
