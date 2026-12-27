#!/usr/bin/env python3
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Check the definitions kept when a capture continues into a results directory that has some.

usage: check_continue.py --infer INFER --out DIR -- INFER_OPTION...

The sources are the continue_*.c files. Each scenario captures into its own results directory
under DIR, analyzes it and checks which of the callers are reported:
1. continue_edited_v1.c alone reports nothing, and continue_edited_v2.c, its edit, captured on
   its own (the control) reports both callers. A copy of the first version is captured, then gets
   the content of the second, where a weak definition became plain and a strong one became weak
   with a renamed formal, and is captured again with --continue: the second version is analyzed.
2. --continue --merge-capture of a weak definition from another file into a results directory
   that has the strong one: the strong one is kept.
3. the same with the strong definition merged into a results directory that has the weak one.
4. the second version of the copy, captured on its own and merged with --continue into the
   results directory that has the first version: the newer capture of the file is kept.
5. a copy of continue_superseded_v1.c with two strong definitions is captured, then gets the
   content of continue_superseded_v2.c, which removes one and makes the other weak, and is
   captured on its own; that capture and one of continue_superseded_weak.c, which defines both
   weakly, are merged with --continue into the results directory of the first version, in both
   orders: the obsolete strong definitions are not kept.
"""

import argparse
import re
import shutil
import subprocess
import sys
from pathlib import Path

FIRST, SECOND = Path("continue_edited_v1.c"), Path("continue_edited_v2.c")
EDITED_CALLER = Path("continue_edited_caller.c")
EDITED_BAD = ["strong_to_weak_edit_bad", "weak_to_plain_edit_bad"]
DESTINATION_STRONG, DESTINATION_WEAK = (Path("continue_destination_strong.c"),
                                        Path("continue_destination_weak.c"))
DESTINATION_CALLER = Path("continue_destination_caller.c")
SUPERSEDED_FIRST, SUPERSEDED_SECOND = (Path("continue_superseded_v1.c"),
                                       Path("continue_superseded_v2.c"))
SUPERSEDED_WEAK = Path("continue_superseded_weak.c")
SUPERSEDED_CALLER = Path("continue_superseded_caller.c")
SUPERSEDED_BAD = ["downgraded_definition_bad", "removed_definition_bad"]


def run(cmd):
    cmd = [str(word) for word in cmd]
    result = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    if result.returncode != 0:
        print(f"{' '.join(cmd)} exited {result.returncode}", file=sys.stderr)
        print(result.stdout, file=sys.stderr)
        sys.exit(1)


def reported(infer, results_dir):
    out = results_dir / "issues.exp.continue"
    run([infer, "report", "-q", "--results-dir", results_dir, "--issues-tests", out])
    return sorted(set(re.findall(r", (\w+), \d+, ", out.read_text())))


def fresh(path):
    if path.exists():
        shutil.rmtree(path)
    path.mkdir(parents=True)
    return path


def main():
    argv = sys.argv[1:]
    options = []
    if "--" in argv:
        split = argv.index("--")
        argv, options = argv[:split], argv[split + 1 :]
    parser = argparse.ArgumentParser()
    parser.add_argument("--infer", required=True, type=Path)
    parser.add_argument("--out", required=True, type=Path)
    args = parser.parse_args(argv)
    infer, out = args.infer, fresh(args.out)

    def capture(results_dir, *sources, extra=()):
        run([infer, "capture", *extra, "--results-dir", results_dir, *options, "--", "clang", "-c",
             *sources])

    def merge_into(results_dir, *capture_dirs):
        merged = [word for capture_dir in capture_dirs
                  for word in ("--merge-capture", capture_dir.resolve())]
        run([infer, "capture", "--continue", "--results-dir", results_dir, *options, *merged])

    def analyze(results_dir):
        run([infer, "analyze", "--results-dir", results_dir, *options])
        return reported(infer, results_dir)

    checks = []

    # 1. the first version alone reports nothing, the second reports both callers, also when it is
    # captured with --continue over the first
    first = out / "edit-first"
    capture(first, FIRST, EDITED_CALLER)
    checks.append(("first version only", analyze(first), []))
    second = out / "edit-second"
    capture(second, SECOND, EDITED_CALLER)
    checks.append(("second version only", analyze(second), EDITED_BAD))
    edited = fresh(out / "edit-work") / FIRST.name
    shutil.copy(FIRST, edited)
    capture(out / "edit", edited, EDITED_CALLER)
    shutil.copy(SECOND, edited)
    capture(out / "edit", edited, extra=["--continue"])
    checks.append(("second version captured with --continue", analyze(out / "edit"), EDITED_BAD))

    # 2. and 3. a strong and a weak definition, one in the results directory, one merged into it
    for name, kept, merged in (("weak merged into strong", DESTINATION_STRONG, DESTINATION_WEAK),
                               ("strong merged into weak", DESTINATION_WEAK, DESTINATION_STRONG)):
        dest, cap = out / f"{name.replace(' ', '-')}", out / f"{name.replace(' ', '-')}-capture"
        capture(dest, kept, DESTINATION_CALLER)
        capture(cap, merged)
        merge_into(dest, cap)
        checks.append((name, analyze(dest), ["strong_merged_or_kept_bad"]))

    # 4. a newer capture of the same file merged into the results directory replaces its rows
    remerged = fresh(out / "remerge-work") / FIRST.name
    shutil.copy(FIRST, remerged)
    capture(out / "remerge", remerged, EDITED_CALLER)
    shutil.copy(SECOND, remerged)
    capture(out / "remerge-capture", remerged)
    merge_into(out / "remerge", out / "remerge-capture")
    checks.append(("second version captured and merged", analyze(out / "remerge"), EDITED_BAD))

    # 5. the newer capture of a file and weak definitions of another, merged in both orders into
    # the results directory of the older capture
    superseded = fresh(out / "superseded-work") / SUPERSEDED_FIRST.name
    shutil.copy(SUPERSEDED_FIRST, superseded)
    orders = ("recapture first", "weak definitions first")
    for order in orders:
        capture(out / f"superseded-{order.replace(' ', '-')}", superseded, SUPERSEDED_CALLER)
    shutil.copy(SUPERSEDED_SECOND, superseded)
    capture(out / "superseded-recapture", superseded)
    capture(out / "superseded-weak", SUPERSEDED_WEAK)
    for order in orders:
        inputs = [out / "superseded-recapture", out / "superseded-weak"]
        if order != orders[0]:
            inputs.reverse()
        dest = out / f"superseded-{order.replace(' ', '-')}"
        merge_into(dest, *inputs)
        checks.append((f"obsolete definitions, {order}", analyze(dest), SUPERSEDED_BAD))

    failed = False
    for name, found, expected in checks:
        if found == expected:
            print(f"{name}: {expected or 'nothing'} reported")
        else:
            failed = True
            print(f"{name}: reported {found}, expected {expected}", file=sys.stderr)
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
