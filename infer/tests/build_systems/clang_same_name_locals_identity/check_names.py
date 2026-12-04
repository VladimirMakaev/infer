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
units agree on every procedure (by full procedure UID)."""

import hashlib
import re
import sqlite3
import sys
from pathlib import Path

here = Path(__file__).resolve().parent
lines = (here / "shared.h").read_text().splitlines()
# every declaration of the macro starts at the expansion SHARED_BODY() in rank_test
(line, text) = next((n + 1, l) for n, l in enumerate(lines) if "{ SHARED_BODY(); }" in l)
position = "%d:%d" % (line, text.index("SHARED_BODY") + 1)
ranks = {}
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
    return "the lambda's call operator" if "::operator()" in uid else uid.split("{")[0]


units = [names(Path(db) / "capture.db") for db in sys.argv[1:3]]
shared = sorted(uid for uid in set(units[0]) & set(units[1]) if units[0][uid] or units[1][uid])
for uid in shared:
    for name, unit in zip("ab", units):
        found = sorted(ranks.get(h.decode(), "unknown") for h in unit[uid])
        print("%s, unit %s: item ranks %s" % (describe(uid), name, found))
agree = all(units[0][uid] == units[1][uid] for uid in shared)
print("serialized names identical in both units: %s" % ("yes" if agree else "no"))
