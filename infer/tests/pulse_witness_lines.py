#!/usr/bin/env python3
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Print how each manifest issue of a Pulse run has a state in the summaries.

  pulse_witness_lines.py SUMMARIES REPORT

SUMMARIES is the output of `infer debug --procedures --procedures-summary-json --select all` and
REPORT is the run's report.json. One line per Pulse summary, sorted:

  <procedure> | disjuncts <n> | error disjuncts <n> | witnesses [<issue_type>:<line>:<disj|nondisj>, ...]
    | unwitnessed [<issue_type>:<line>, ...]

on one line. A witness is an entry of the summary's `manifest_witnesses`; its issue type is the one
of the report.json row of the same procedure and line. "unwitnessed" lists the manifest
invalid-access and uninitialized-value rows of report.json that have neither an error disjunct
(AbortProgram) nor a witness for their line.
"""

import json
import sys

# report.json issue types of the two diagnostics that get a witness (PulseManifestWitness)
INVALID_ACCESS = {
    "COMPARED_TO_NULL_AND_DEREFERENCED",
    "CONSTANT_ADDRESS_DEREFERENCE",
    "NIL_BLOCK_CALL",
    "NIL_INSERTION_INTO_COLLECTION",
    "NIL_MESSAGING_TO_NON_POD",
    "NULL_ARGUMENT",
    "NULLPTR_DEREFERENCE",
    "OPTIONAL_EMPTY_ACCESS",
    "PULSE_REFERENCE_STABILITY",
    "SPAN_OUT_OF_BOUNDS",
    "STRING_VIEW_OUT_OF_BOUNDS",
    "USE_AFTER_DELETE",
    "USE_AFTER_FREE",
    "USE_AFTER_LIFETIME",
    "VECTOR_INVALIDATION",
}
UNINITIALIZED = {"PULSE_UNINITIALIZED_VALUE", "PULSE_UNINITIALIZED_CONST", "PULSE_DICT_MISSING_KEY"}
ISSUE_TYPES = {"AccessToInvalidAddress": INVALID_ACCESS, "ReadUninitialized": UNINITIALIZED}


def qualified(name):
    # QualifiedCppName is stored innermost first
    return "::".join(reversed(name))


def procedure_name(proc):
    kind, fields = proc
    if kind == "C":
        return qualified(fields["c_name"])
    if kind == "ObjC_Cpp":
        class_kind, class_fields = fields["class_name"]
        if class_kind == "CppClass":
            return qualified(class_fields["name"]) + "::" + fields["method_name"]
    sys.exit("pulse_witness_lines.py: unsupported procedure name %s" % json.dumps(proc))


def diagnostic_key(diagnostic):
    """(diagnostic kind, line) of a witnessed diagnostic, as PulseDiagnostic.get_location finds it"""
    kind, fields = diagnostic
    if kind not in ISSUE_TYPES:
        return None
    if fields["calling_context"]:
        location = fields["calling_context"][0][1]
    else:
        trace = fields["access_trace" if kind == "AccessToInvalidAddress" else "trace"]
        location = trace[1]["location"]
    return (kind, location["line"])


def issue_types_at(rows, kind, line):
    return sorted({r["bug_type"] for r in rows if r["line"] == line and r["bug_type"] in ISSUE_TYPES[kind]})


def summary_line(name, summary, rows):
    disjuncts = summary["pre_post_list"]
    errors = [
        d[1][1]["diagnostic"] for d in disjuncts if d[0] == "Stopped" and d[1][0] == "AbortProgram"
    ]
    covered = {key for key in map(diagnostic_key, errors) if key is not None}
    witnesses = []
    for witness in summary.get("manifest_witnesses", []):
        kind, line = key = diagnostic_key(witness["diagnostic"])
        covered.add(key)
        issue_type = "/".join(issue_types_at(rows, kind, line)) or "?"
        witnesses.append("%s:%d:%s" % (issue_type, line, "nondisj" if witness["non_disj"] else "disj"))
    unwitnessed = sorted(
        "%s:%d" % (r["bug_type"], r["line"])
        for r in rows
        if not any(
            r["bug_type"] in ISSUE_TYPES[kind] and r["line"] == line for kind, line in covered
        )
        and any(r["bug_type"] in types for types in ISSUE_TYPES.values())
    )
    return "%s | disjuncts %d | error disjuncts %d | witnesses [%s] | unwitnessed [%s]" % (
        name,
        len(disjuncts),
        len(errors),
        ", ".join(witnesses),
        ", ".join(unwitnessed),
    )


def main(argv):
    if len(argv) != 3:
        sys.exit(__doc__)
    with open(argv[1]) as f:
        summaries = json.load(f)
    with open(argv[2]) as f:
        report = json.load(f)
    rows_of = {}
    for row in report:
        rows_of.setdefault(row["procedure"], []).append(row)
    lines = []
    seen = set()
    for proc, payloads in summaries:
        for checker, payload in payloads:
            if checker != "pulse":
                continue
            name = procedure_name(proc)
            seen.add(name)
            rows = rows_of.get(name, [])
            lines.append(summary_line(name, payload["main"], rows))
            for i, (_, specialized) in enumerate(payload.get("specialized", [])):
                lines.append(summary_line("%s (specialized #%d)" % (name, i), specialized, rows))
    for name, rows in rows_of.items():
        if name not in seen:
            lines.append(summary_line(name + " (no summary)", {"pre_post_list": []}, rows))
    for line in sorted(lines):
        print(line)


if __name__ == "__main__":
    main(sys.argv)
