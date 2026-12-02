# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Checks of capture_db_compat.

1. The results directory, captured over several runs with --continue, holds only protobuf rows
   (every one checked by --capture-check-codec when it was captured).
2. The row kept for the function dup, which a.cpp and b.cpp both define, is the same whatever the
   order of the captures and through --merge-capture.
3. A results directory of another format (here: from before the capture schema was recorded) is
   refused when opened; a database whose capture marker is missing, of another major version or of
   a newer minor version is refused when opened and when merged, before anything is copied.
4. Recapturing hello.c with --mark-unchanged-procs after the analysis (an incremental capture, as
   in incremental_analysis_invalidate_only) writes procedures rows of the analysis database
   (Procdesc.mark_if_unchanged), in protobuf, and the analysis reads them.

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


def protobuf_census(results_dir):
    """(BLOB values, of which with the protobuf header) over the capture database and the procedures
    of the analysis database"""
    total = protobuf = 0
    for db_name, queries in (("capture.db", ("SELECT proc_attributes, cfg, callees FROM procedures",
                                            "SELECT type_environment, integer_type_widths, procedure_names FROM source_files")),
                             ("results.db", ("SELECT proc_attributes, cfg, callees FROM procedures",))):
        db = sqlite3.connect(f"{results_dir}/{db_name}")
        for q in queries:
            for row in db.execute(q):
                for v in row:
                    if isinstance(v, bytes):
                        total += 1
                        protobuf += v[:4] == b"\0IPB"
        db.close()
    return total, protobuf


def kept_dup(d):
    _, out = run([infer, "debug", "-o", d, "--procedures", "--procedures-attributes"])
    unit = re.search(r"dup.*?translation_unit[^\n]*?\b([ab])\.cpp", out, re.S)
    return unit.group(1) + ".cpp" if unit else "?"


for d in (results, reversed_dir, merged):
    total, protobuf = protobuf_census(d)
    check(total > 0 and protobuf == total, f"{d}: only protobuf ({protobuf} of {total})")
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


# databases whose capture marker is missing, of another major version or of a newer minor version:
# refused when opened and when merged, before anything is copied
def with_marker(name, sql):
    d = f"infer-out-{name}"
    shutil.rmtree(d, ignore_errors=True)
    shutil.copytree(reversed_dir, d)
    db = sqlite3.connect(f"{d}/capture.db")
    db.executescript(sql)
    db.commit()
    db.close()
    return d


for name, sql in (("unmarked", "DROP TABLE capture_meta; PRAGMA user_version = 0;"),
                  ("other-major", "UPDATE capture_meta SET major = major + 1; PRAGMA user_version = 2;"),
                  ("newer-minor", "UPDATE capture_meta SET minor = minor + 1;")):
    d = with_marker(name, sql)
    code, out = run([infer, "debug", "-o", d, "--procedures"])
    check(code != 0 and "Recapture with this Infer" in out, f"a {name} database is refused when opened: exit {code}")
    merged_into = f"infer-out-merge-{name}"
    shutil.rmtree(merged_into, ignore_errors=True)
    code, out = run(capture.split() + ["--merge-capture", os.path.abspath(d), "-o", merged_into])
    copied = 0
    if os.path.exists(f"{merged_into}/capture.db"):
        db = sqlite3.connect(f"{merged_into}/capture.db")
        copied = db.execute("SELECT count(*) FROM procedures").fetchone()[0]
        db.close()
    check(code != 0 and "Recapture with this Infer" in out and copied == 0,
          f"a {name} database is refused when merged, before any copy: exit {code}, {copied} rows copied")

code, out = run(capture.split() + ["--mark-unchanged-procs", "-o", results, "--", "clang", "-c",
                                   "../codetoanalyze/hello.c"])
check(code == 0, f"recapture of hello.c: exit {code}")
db = sqlite3.connect(f"{results}/results.db")
analysis_rows = [a for (a,) in db.execute("SELECT proc_attributes FROM procedures")]
db.close()
check(analysis_rows and all(a[:4] == b"\0IPB" for a in analysis_rows),
      f"the analysis database's procedures rows are protobuf ({len(analysis_rows)} rows)")
code, out = run([infer, "debug", "-o", results, "--procedures", "--procedures-attributes", "--procedures-cfg"])
check(code == 0, f"the procedures read back after the recapture: exit {code}")

print(f"{len(failures)} failure(s)")
sys.exit(1 if failures else 0)
