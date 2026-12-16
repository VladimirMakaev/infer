#!/usr/bin/env python3
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""--timeout-total budgets each analysis target together with the callees it analyses. A callee in a
dependency, analysed on demand only, would spend the budget of the procedure of the program that
calls it; so with --timeout-total the dependency files stay targets, each with its own budget, and
only the issues located in them are left out of the report.

Generates lib.Chain, a chain of 350 static methods of which the last returns null, compiles it
outside Infer, captures Budget.java with --dependencies against it, and analyses with
--timeout-total 0.1 -j 1, restricted to Budget.java and Chain's class file. Checks that both files
are analysis targets; the report, Budget.callerBad() included, is printed by the test.
"""

import argparse
import re
import shlex
import shutil
import subprocess
import sys
from pathlib import Path

STEPS = 350


def run(cmd):
    result = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    if result.returncode != 0:
        sys.stdout.write(result.stdout)
        raise SystemExit(f"command failed ({result.returncode}): {' '.join(cmd)}")
    return result.stdout


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--infer", required=True)
    parser.add_argument("--javac", required=True)
    parser.add_argument("--infer-options", default="")
    parser.add_argument("--build", required=True)
    parser.add_argument("--results-dir", required=True)
    args = parser.parse_args()
    options = shlex.split(args.infer_options)
    build = Path(args.build).resolve()
    shutil.rmtree(build, ignore_errors=True)
    source = build / "src" / "lib" / "Chain.java"
    source.parent.mkdir(parents=True)
    steps = [f"  public static Object step{i:03d}() {{\n    return step{i + 1:03d}();\n  }}\n"
             for i in range(STEPS - 1)]
    steps.append(f"  public static Object step{STEPS - 1:03d}() {{\n    return null;\n  }}\n")
    source.write_text("package lib;\n\npublic class Chain {\n" + "".join(steps) + "}\n")
    library = build / "lib"
    app = build / "app"
    run([args.javac, "-g", "-d", str(library), str(source)])
    run([args.infer, "capture", "--results-dir", args.results_dir, *options, "--dependencies",
         "--", args.javac, "-g", "-cp", str(library), "-d", str(app), "Budget.java"])
    out = run([args.infer, "analyze", "--results-dir", args.results_dir, *options, "-j", "1",
               "--timeout-total", "0.1", "--source-files-filter",
               r".*\(Budget\.java\|Chain\.class\)$"])
    found = re.search(r"Found (\d+)\D", out)
    if found is None or found.group(1) != "2":
        sys.stdout.write(out)
        raise SystemExit("expected Budget.java and Chain's class file as the 2 analysis targets")
    return 0


if __name__ == "__main__":
    sys.exit(main())
