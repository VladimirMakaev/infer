#!/usr/bin/env python3
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""A class the program defines stays part of the program when it is captured again as a dependency
from another build of it, even one that shares no method with the program's.

The program captures an earlier lib.Library from source (an int constructor, originalValue() and
originalBad()). Caller.java is compiled against the rebuilt Library.java (a long constructor,
nullValue(), goodValue() and ownBad()) and captured with --dependencies, which captures the rebuilt
class file. The two captures are combined in five ways, all analysed with -j 4: the dependency
capture merged into the program's results (the control, printed by the test), both merged into
empty results in either order, captured one after the other with --continue, and reactive. Each
must report what the control reports, including Library.ownBad(), which only the rebuilt class has,
and Library.originalBad(), which only the program's has; reactive reports the files it analyses,
the fresh ones, so not Library.originalBad().
"""

import argparse
import json
import shlex
import shutil
import subprocess
import sys
from pathlib import Path

ORIGINAL = """package lib;

public class Library {

  public Library(int tag) {}

  public static Object originalValue() {
    return new Object();
  }

  public static int originalBad() {
    Object ref = null;
    return ref.hashCode();
  }
}
"""
MUST_REPORT = ["lib.Library.ownBad():int", "lib.Library.originalBad():int",
               "app.Caller.callerBad():int"]


def run(cmd):
    result = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    if result.returncode != 0:
        sys.stdout.write(result.stdout)
        raise SystemExit(f"command failed ({result.returncode}): {' '.join(cmd)}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--infer", required=True)
    parser.add_argument("--javac", required=True)
    parser.add_argument("--infer-options", default="")
    parser.add_argument("--build", required=True)
    parser.add_argument("--control", required=True, type=Path)
    args = parser.parse_args()
    options = shlex.split(args.infer_options)
    build = Path(args.build).resolve()
    shutil.rmtree(build, ignore_errors=True)
    original = build / "original" / "Library.java"
    original.parent.mkdir(parents=True)
    original.write_text(ORIGINAL)
    count = [0]

    def classes_dir():
        count[0] += 1
        out = build / f"classes-{count[0]}"
        out.mkdir()
        return str(out)

    library = classes_dir()
    run([args.javac, "-g", "-d", library, "Library.java"])

    def infer(command, out, *rest):
        run([args.infer, command, "--results-dir", str(out), *options, "-j", "4", *rest])

    def program(out, *extra):
        infer("capture", out, *extra, "--", args.javac, "-g", "-d", classes_dir(), str(original))

    def dependency(out, *extra):
        infer("capture", out, *extra, "--dependencies", "--", args.javac, "-g", "-cp", library,
              "-d", classes_dir(), "Caller.java")

    def merge(out, sources, *extra):
        infer("capture", out, *extra,
              *[arg for source in sources for arg in ("--merge-capture", str(source))])

    program_only = build / "program"
    dependency_only = build / "dependency"
    program(program_only)
    dependency(dependency_only)

    def merge_into_program(out):
        program(out)
        merge(out, [dependency_only], "--continue")

    def merge_program_then_dependency(out):
        merge(out, [program_only, dependency_only])

    def merge_dependency_then_program(out):
        merge(out, [dependency_only, program_only])

    def capture_continue(out):
        program(out)
        dependency(out, "--continue")

    def reactive(out):
        program(out)
        infer("analyze", out)
        dependency(out, "--reactive")

    # name, results directory, combination, options of the last analysis, procedures of the control
    # it does not report: a reactive analysis reports the files it analyses, the fresh ones, not
    # the program's Library.java, analysed before
    combinations = [
        ("merge into program", args.control.resolve(), merge_into_program, [], []),
        ("merge program then dependency", build / "merge-pd", merge_program_then_dependency, [],
         []),
        ("merge dependency then program", build / "merge-dp", merge_dependency_then_program, [],
         []),
        ("capture --continue", build / "continue", capture_continue, [], []),
        ("reactive", build / "reactive", reactive, ["--reactive"],
         ["lib.Library.originalBad():int"]),
    ]
    control = None
    ok = True
    for name, out, combine, analyze_options, not_reported in combinations:
        shutil.rmtree(out, ignore_errors=True)
        combine(out)
        infer("analyze", out, *analyze_options)
        with open(out / "report.json") as report:
            issues = sorted({(i["procedure"], i["bug_type"]) for i in json.load(report)})
        procedures = [procedure for procedure, _ in issues]
        missing = [p for p in MUST_REPORT if p not in procedures and p not in not_reported]
        if missing:
            print(f"{name}: not reported: {missing}")
            ok = False
        if "app.Caller.callerOk():int" in procedures:
            print(f"{name}: reported callerOk()")
            ok = False
        if control is None:
            control = issues
        else:
            expected = [issue for issue in control if issue[0] not in not_reported]
            if issues != expected:
                print(f"{name}: report {issues}, expected {expected}")
                ok = False
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
