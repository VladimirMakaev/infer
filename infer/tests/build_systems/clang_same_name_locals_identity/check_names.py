#!/usr/bin/env python3
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Compare the serialized names of the locals of shared.h captured from two translation units.

A local is named after the line and column of its declaration, plus a rank when it shares them
with a same-named local of its procedure or of a procedure it can capture from: the name is
item{md5("line:column")} for rank 0 and item{md5("line:column#rank")} otherwise. Prints, for each
procedure of shared.h with locals, the ranks of its item names in each unit, and whether the
units agree on every procedure (by full procedure UID). The locals of a default argument are named
after where the declaration that writes it is written instead, printed as "definition": two of them
in one procedure are two distinct names. Then prints the reports of each unit analyzed alone."""

import hashlib
import json
import re
import sqlite3
import sys
from pathlib import Path

here = Path(__file__).resolve().parent
lines = (here / "shared.h").read_text().splitlines()


def expansion(marker, macro):
    """the line and the position of the expansion of [macro] on the line containing [marker]"""
    (line, text) = next((n + 1, l) for n, l in enumerate(lines) if marker in l)
    return line, "%d:%d" % (line, text.index(macro) + 1)


# every declaration of a macro starts at its expansion: SHARED_BODY() in rank_test, DEFAULT_BODY()
# in the default argument of default_rank_test
body_line, body_position = expansion("{ SHARED_BODY(); }", "SHARED_BODY")
default_line, default_position = expansion("int default_rank_test(", "DEFAULT_BODY")
block_line = expansion("{ TWO_BLOCK_DEFAULTS(", "TWO_BLOCK")[0]
inherited_line = expansion("int inherited_default(", "BLOCK_DEFAULT")[0]
lambdas = {
    body_line: "the lambda's call operator",
    default_line: "the default argument lambda's call operator",
    block_line: "a block-scope default lambda's call operator",
    inherited_line: "the inherited default lambda's call operator",
}
ranks = {}
for position in (body_position, default_position):
    for rank in range(8):
        suffix = "#%d" % rank if rank else ""
        ranks[hashlib.md5((position + suffix).encode()).hexdigest()] = str(rank)


def names(db):
    with sqlite3.connect(db) as conn:
        query = "select proc_uid, proc_attributes, cfg from procedures order by proc_uid"
        rows = conn.execute(query)
        return {uid: sorted(set(re.findall(rb"item\{([0-9a-f]{32})\}", attr + (cfg or b""))))
                for uid, attr, cfg in rows}


def describe(uid):
    if "::operator()" not in uid:
        return uid.split("{")[0]
    return lambdas[int(re.search(r"lambda_shared\.h:(\d+)_", uid).group(1))]


units = [names(Path(db) / "capture.db") for db in sys.argv[1:3]]
shared = sorted(uid for uid in set(units[0]) & set(units[1]) if units[0][uid] or units[1][uid])
for uid in shared:
    for name, unit in zip("ab", units):
        found = sorted(ranks.get(h.decode(), "definition") for h in unit[uid])
        print("%s, unit %s: item ranks %s" % (describe(uid), name, found))
agree = all(units[0][uid] == units[1][uid] for uid in shared)
print("serialized names identical in both units: %s" % ("yes" if agree else "no"))
for name, db in zip("ab", sys.argv[1:3]):
    reports = json.load(open(Path(db) / "report.json"))
    found = sorted("%s line %d" % (r["procedure"].split("(")[0], r["line"]) for r in reports)
    print("unit %s alone reports: %s" % (name, found))
