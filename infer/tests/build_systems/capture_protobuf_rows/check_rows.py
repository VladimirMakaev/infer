# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Checks of the protobuf rows of a capture of strings.c.

1. Every text field of the schema is `bytes`: a standard protobuf reader refuses non-UTF-8 in a
   `string` field, and Infer's strings (C string literals among them) are arbitrary bytes.
2. The literals of strings.c are stored byte for byte, NUL and non-UTF-8 bytes included.
3. The reader dies, naming the problem, on rows that are malformed inside a oneof or a nested
   message: a CFG node kind and a type environment struct are rewritten in copies of the results
   directory, and `infer debug` and `infer analyze` must exit non-zero with the diagnostic.
4. The same for known attribute fields with the wrong wire type (in CFGs and in attribute rows),
   field keys past their limits, fields the schema does not have, a second occurrence of a singular
   field, and the row header and zstd frame (schema version, dictionary, checksum, truncation).
5. An intern-table entry nobody refers to is not decoded by the analysis, but `infer debug
   --capture-roundtrip` decodes it and reports it.

Rows are decompressed and recompressed with the zstd command-line tool and the dictionaries of the
schema (infer/src/captureproto/dict).

Usage: check_rows.py INFER RESULTS_DIR PROTO_DIR WORK_DIR
"""

import re
import shutil
import tempfile
import sqlite3
import subprocess
import sys
from pathlib import Path

infer, results, proto_dir, work = sys.argv[1], Path(sys.argv[2]), Path(sys.argv[3]), Path(sys.argv[4])
HEADER = 7  # "\0IPB", schema major, schema minor, payload kind; then one zstd frame
failures = []


def check(ok, what):
    print(("ok   " if ok else "FAIL ") + what)
    if not ok:
        failures.append(what)


def varint(b, pos):
    acc = shift = 0
    while True:
        c = b[pos]
        pos += 1
        acc |= (c & 127) << shift
        if c < 128:
            return acc, pos
        shift += 7


def enc_varint(i):
    out = bytearray()
    while i > 127:
        out.append((i & 127) | 128)
        i >>= 7
    return bytes(out) + bytes([i])


def fields(b):
    pos, out = 0, []
    while pos < len(b):
        tag, pos = varint(b, pos)
        num, wire = tag >> 3, tag & 7
        if wire == 0:
            value, pos = varint(b, pos)
        elif wire == 2:
            n, pos = varint(b, pos)
            value, pos = b[pos : pos + n], pos + n
        elif wire in (1, 5):
            n = 8 if wire == 1 else 4
            value, pos = b[pos : pos + n], pos + n
        else:
            raise ValueError(f"wire type {wire}")
        if pos > len(b):
            raise ValueError("truncated")
        out.append((num, wire, value))
    return out


def pack(fs):
    out = b""
    for num, wire, value in fs:
        out += enc_varint((num << 3) | wire)
        out += enc_varint(value) if wire == 0 else enc_varint(len(value)) + value if wire == 2 else value
    return out


def frame_dictionary(frame):
    """the dictionary id a zstd frame header names (RFC 8878, 3.1.1.1), 0 for none"""
    fhd = frame[4]
    size = [0, 1, 2, 4][fhd & 3]
    pos = 5 + (0 if (fhd >> 5) & 1 else 1)
    return int.from_bytes(frame[pos : pos + size], "little")


def dictionary_args(dict_id):
    if dict_id == 0:
        return []
    (path,) = (proto_dir / "dict").glob(f"{dict_id}-*.zdict")
    return ["-D", str(path)]


def zstd(args, data):
    with tempfile.NamedTemporaryFile() as f:  # a file, so that the frame records the content size
        f.write(data)
        f.flush()
        return subprocess.run(["zstd", "-q", "-c"] + args + [f.name], check=True, stdout=subprocess.PIPE).stdout


def payload_of(stored):
    return zstd(["-d"] + dictionary_args(frame_dictionary(stored[HEADER:])), stored[HEADER:])


def with_payload(stored, payload):
    """[stored] with its payload replaced, compressed as capture compresses it"""
    args = ["-3", "--check"] + dictionary_args(frame_dictionary(stored[HEADER:]))
    return stored[:HEADER] + zstd(args, payload)


def rewrite(fs, num, f):
    """[fs] with the value of every field [num] replaced by [f value]"""
    return [(n, w, f(v) if n == num else v) for n, w, v in fs]


def length_delimited_values(b, depth=0):
    """every length-delimited value in [b], and in the values that parse as messages"""
    try:
        fs = fields(b)
    except (ValueError, IndexError):
        return
    for _, wire, value in fs:
        if wire == 2:
            yield value
            if depth < 32:
                yield from length_delimited_values(value, depth + 1)


# 1. the schema
string_fields = [f"{p.name}: {l.strip()}" for p in sorted(proto_dir.glob("*.proto"))
                 for l in p.read_text().splitlines()
                 if re.match(r"\s*(repeated |optional )?string \w+ = \d+;", l)]
check(not string_fields, "no text field of the schema is a protobuf string " + str(string_fields))

db = sqlite3.connect(results / "capture.db")
cfgs = dict(db.execute("SELECT proc_uid, cfg FROM procedures WHERE cfg IS NOT NULL").fetchall())
tenvs = db.execute("SELECT source_file, type_environment FROM source_files WHERE typeof(type_environment) = 'blob'").fetchall()
db.close()


def cfg_of(name):
    uids = [u for u in cfgs if name in u]
    assert len(uids) == 1, (name, uids)
    return uids[0], cfgs[uids[0]]


# 2. the literals, byte for byte
for name, literal in (("not_utf8_ok", b"\xff\x80"), ("embedded_nul_ok", b"a\x00b\xfe")):
    _, row = cfg_of(name)
    check(row.startswith(b"\x00IPB") and literal in set(length_delimited_values(payload_of(row))),
          f"{name}: the CFG row holds the literal {literal!r} as a field value")


def run(label, args, want_fail, diagnostic):
    r = subprocess.run([infer] + args, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    out = r.stdout.decode(errors="replace")
    if want_fail:
        # [diagnostic]: a string, or a tuple of acceptable ones
        ok = any(d in out for d in (diagnostic if isinstance(diagnostic, tuple) else (diagnostic,)))
        check(r.returncode != 0 and ok, f"{label}: exit {r.returncode}, diagnostic {diagnostic!r}")
    else:
        check(r.returncode == 0, f"{label}: exit {r.returncode}")


def corrupt(label, table, key_column, key, column, value):
    dst = work / label
    shutil.rmtree(dst, ignore_errors=True)
    shutil.copytree(results, dst)
    db = sqlite3.connect(dst / "capture.db")
    db.execute(f"UPDATE {table} SET {column} = ? WHERE {key_column} = ?", (value, key))
    db.commit()
    db.close()
    return dst


# 3a. the node kind of the start node of a CFG (CfgRow.procdesc = 3, Procdesc.nodes = 2,
#     Node.kind = 6, NodeKind.start_node = 1)
uid, row = cfg_of("null_dereference_bad")
START = b"\x08\x01"


def with_start_kind(kind):
    def node(n):
        nf = fields(n)
        return pack(rewrite(nf, 6, lambda k: kind)) if (6, 2, START) in nf else n

    def procdesc(p):
        return pack(rewrite(fields(p), 2, node))

    out = with_payload(row, pack(rewrite(fields(payload_of(row)), 3, procdesc)))
    assert out != row or kind == START
    return out


CFG = "malformed protobuf Cfg in the capture database"
for label, kind, diagnostic in (
    ("truncated-field", b"\x0a\x01", "no node kind case 1 with wire type 2"),
    ("known-then-unknown", START + b"\xa0\x06\x01", "node kind with a second case"),
    ("unknown-then-known", b"\xa0\x06\x01" + START, "no node kind case 100 with wire type 0"),
    ("unknown-only", b"\xa0\x06\x01", "no node kind case 100 with wire type 0"),
    ("two-known-cases", START + b"\x10\x01", "node kind with a second case"),
):
    dst = corrupt(label, "procedures", "proc_uid", uid, "cfg", with_start_kind(kind))
    run(f"cfg {label}: infer debug", ["debug", "-o", str(dst), "--procedures", "--procedures-cfg"], True, CFG)
    run(f"cfg {label}: infer analyze", ["analyze", "-o", str(dst)], True, CFG)
    run(f"cfg {label}: diagnostic", ["debug", "-o", str(dst), "--procedures", "--procedures-cfg"], True, diagnostic)

dst = corrupt("unchanged", "procedures", "proc_uid", uid, "cfg", with_start_kind(START))
run("cfg unchanged (control): infer debug", ["debug", "-o", str(dst), "--procedures", "--procedures-cfg"], False, "")

# 3b. the class info of a struct of a type environment (TenvRow.entries = 3, TenvEntry.def = 2,
#     StructDef.class_info = 8)
check(len(tenvs) == 1, f"one per-file type environment ({len(tenvs)})")
source, tenv = tenvs[0]


def with_class_info(info):
    def entry(e):
        return pack(rewrite(fields(e), 2, lambda d: pack(rewrite(fields(d), 8, lambda _: info))))

    return with_payload(tenv, pack(rewrite(fields(payload_of(tenv)), 3, entry)))


TENV = "malformed protobuf Tenv in the capture database"
dst = corrupt("tenv-unknown-case", "source_files", "source_file", source, "type_environment", with_class_info(b"\xa0\x06\x01"))
run("tenv unknown case: infer debug --capture-roundtrip", ["debug", "-o", str(dst), "--capture-roundtrip"], True, TENV)
run("tenv unknown case: infer analyze", ["analyze", "-o", str(dst)], True, TENV)
run("tenv unknown case: diagnostic", ["debug", "-o", str(dst), "--capture-roundtrip"], True, "no class info case 100 with wire type 0")
dst = corrupt("tenv-truncated-field", "source_files", "source_file", source, "type_environment", with_class_info(b"\x12\x05\x08\x01"))
run("tenv nested message running past its parent: infer debug --capture-roundtrip", ["debug", "-o", str(dst), "--capture-roundtrip"], True, TENV)

# 4. strictness of every other part of a row (review r2): known fields of the attributes with the
#    wrong wire type, field keys and varints at and past their limits, an unused intern-table entry


def append(stored, extra):
    """[stored] with [extra] bytes (encoded fields) appended to its payload"""
    return with_payload(stored, payload_of(stored) + extra)


def attrs_rewrite(stored, outer, f):
    """the ProcAttributes message of a row ([outer]: a CFG row, or an attributes row) rewritten by
    [f] on its bytes"""
    if outer == "cfg":  # CfgRow.procdesc = 3, Procdesc.attributes = 1
        return with_payload(stored, pack(rewrite(fields(payload_of(stored)), 3,
                                                 lambda p: pack(rewrite(fields(p), 1, f)))))
    return with_payload(stored, pack(rewrite(fields(payload_of(stored)), 3, f)))  # ProcAttributesRow


db = sqlite3.connect(results / "capture.db")
attr_uid, attr_row = db.execute(
    "SELECT proc_uid, proc_attributes FROM procedures WHERE proc_uid LIKE '%null_dereference_bad%'").fetchone()
db.close()
ATTRS = "malformed protobuf ProcAttributes in the capture database"


def must_fail(label, column, key, value, what, diagnostic):
    table, key_column = ("source_files", "source_file") if column == "type_environment" else ("procedures", "proc_uid")
    dst = corrupt(label, table, key_column, key, column, value)
    cmd = (["debug", "-o", str(dst), "--procedures", "--procedures-cfg"] if column == "cfg"
           else ["debug", "-o", str(dst), "--procedures", "--procedures-attributes"] if column == "proc_attributes"
           else ["debug", "-o", str(dst), "--capture-roundtrip"])
    run(f"{label}: infer debug", cmd, True, what)
    run(f"{label}: infer analyze", ["analyze", "-o", str(dst)], True, what)
    run(f"{label}: diagnostic", cmd, True, diagnostic)


def must_pass(label, column, key, value):
    table, key_column = ("procedures", "proc_uid")
    dst = corrupt(label, table, key_column, key, column, value)
    cmd = ["debug", "-o", str(dst), "--procedures", "--procedures-cfg"] if column == "cfg" else \
          ["debug", "-o", str(dst), "--procedures", "--procedures-attributes"]
    run(f"{label} (valid): infer debug", cmd, False, "")
    run(f"{label} (valid): infer analyze", ["analyze", "-o", str(dst)], False, "")


# known fields of ProcAttributes with a wrong wire type: message and bytes fields as varints, and a
# bool field as a length-delimited field, inside a CFG and in a stored attributes row
for f in (4, 5, 24, 31, 34, 37, 38, 41):
    bad = enc_varint(f << 3) + b"\x01"
    must_fail(f"attributes field {f} as a varint, in a CFG", "cfg", uid,
              attrs_rewrite(row, "cfg", lambda a: a + bad), CFG,
              (f"procedure attributes: no field {f} with wire type 0", f"field {f} repeated"))
    must_fail(f"attributes field {f} as a varint, attributes row", "proc_attributes", attr_uid,
              attrs_rewrite(attr_row, "attrs", lambda a: a + bad), ATTRS,
              (f"procedure attributes: no field {f} with wire type 0", f"field {f} repeated"))
must_fail("attributes bool field 3 length-delimited, attributes row", "proc_attributes", attr_uid,
          attrs_rewrite(attr_row, "attrs", lambda a: a + b"\x1a\x00"), ATTRS,
          ("procedure attributes: no field 3 with wire type 2", "field 3 repeated"))

# field keys: field number 0, 2^29 (one past the maximum), wire type 3; a field the schema does not
# have, even with the largest field number, is malformed (rows of a newer minor are refused by their
# header); a singular field may not occur twice. The varint and uint32 limits are unit tests.
must_fail("field number 0", "cfg", uid, append(row, b"\x00\x01"), CFG, "field number 0")
must_fail("field number 2 to the 29 (its key is past uint32)", "cfg", uid,
          append(row, enc_varint((1 << 29) << 3) + b"\x01"), CFG, "out of range")
must_fail("wire type 3 (group)", "cfg", uid, append(row, enc_varint((100 << 3) | 3)), CFG, "field 100 with wire type 3")
must_fail("unknown field", "cfg", uid, append(row, enc_varint(100 << 3) + b"\x01"), CFG,
          "cfg row: no field 100 with wire type 0")
must_fail("largest field number, unknown", "cfg", uid, append(row, enc_varint(((1 << 29) - 1) << 3) + b"\x01"),
          CFG, "no field 536870911 with wire type 0")
must_fail("schema_minor, now reserved", "cfg", uid, append(row, b"\x08\x01"), CFG, "no field 1 with wire type 0")
procdesc = [v for n, w, v in fields(payload_of(row)) if n == 3][0]
must_fail("a singular field twice", "cfg", uid, append(row, pack([(3, 2, procdesc)])), CFG, "field 3 repeated")
must_fail("length past the row", "cfg", uid,
          with_payload(row, enc_varint((3 << 3) | 2) + enc_varint(len(payload_of(row)) + 100) + payload_of(row)),
          CFG, "runs past its message")

# the header and the frame: schema version, payload kind, dictionary, checksum, one whole frame
def frame_edit(stored, f):
    return stored[:HEADER] + f(bytearray(stored[HEADER:]))


def with_dictionary(frame, dict_id):
    fhd = frame[4]
    assert fhd & 3 == 1, "a one-byte dictionary id"
    frame[5 + (0 if (fhd >> 5) & 1 else 1)] = dict_id
    return bytes(frame)


must_fail("newer schema minor", "cfg", uid, row[:5] + b"\x01" + row[6:], CFG, "written with schema 1.1")
must_fail("other schema major", "cfg", uid, row[:4] + b"\x02" + row[5:], CFG, "written with schema 2.0")
must_fail("payload of another kind", "cfg", uid, row[:6] + b"\x01" + row[7:], CFG, "the value holds a ProcAttributes")
must_fail("unknown zstd dictionary", "cfg", uid, frame_edit(row, lambda f: with_dictionary(f, 99)), CFG,
          "zstd dictionary 99, which this Infer does not have")
must_fail("wrong checksum", "cfg", uid, frame_edit(row, lambda f: bytes(f[:-1] + bytes([f[-1] ^ 1]))), CFG,
          "checksum")
must_fail("truncated frame", "cfg", uid, row[:-5], CFG, "malformed protobuf Cfg")
must_fail("bytes after the frame", "cfg", uid, row + b"\x00", CFG, "not exactly one zstd frame")
must_fail("no frame", "cfg", uid, row[:HEADER], CFG, "no zstd frame after the header")
must_fail("a Marshal value (an older Infer)", "cfg", uid, b"\x84\x95\xa6\xbe" + bytes(20), CFG,
          "no protobuf header: captured by an older Infer")

# an intern-table entry nobody refers to, malformed inside (Tables.types = 1, Typ.desc = 1 announcing
# one missing byte): the analysis never decodes it, the round-trip check decodes every entry
UNUSED = enc_varint((1 << 3) | 2) + b"\x02\x0a\x01"


def with_unused_type(stored):
    return with_payload(stored, pack(rewrite(fields(payload_of(stored)), 2, lambda t: t + UNUSED)))


for label, column, key, stored in (("CFG", "cfg", uid, row), ("tenv", "type_environment", source, tenv)):
    table, key_column = ("source_files", "source_file") if column == "type_environment" else ("procedures", "proc_uid")
    dst = corrupt(f"unused-entry-{label}", table, key_column, key, column, with_unused_type(stored))
    run(f"unused malformed type-table entry, {label}: infer analyze", ["analyze", "-o", str(dst)], False, "")
    run(f"unused malformed type-table entry, {label}: infer debug --capture-roundtrip",
        ["debug", "-o", str(dst), "--capture-roundtrip"], True, "runs past its message")

print(f"{len(failures)} failure(s)")
sys.exit(1 if failures else 0)
