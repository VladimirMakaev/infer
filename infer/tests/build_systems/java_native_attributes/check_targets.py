# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Usage: check_targets.py APP_DUMP MERGED_REPORT DUMP...
# APP_DUMP is the capture of NativeCaller.java alone; each DUMP combines it with the capture of
# NativeMethods.java, in some order.

import json
import re
import sys
from pathlib import Path

# methods of NativeMethods called from NativeCaller, and what their capture records
CAPTURED = {
    "nativeInstanceBad()": "native",
    "nativeStaticBad()": "native",
    "nativeOverloadBad(int)": "native",
    "abstractOk()": "abstract",
    "ordinaryOk()": "defined",
}
CLASSPATH_ONLY = ["abstractOnClasspathOk()", "nativeOnClasspathOk()"]


def procedures(dump):
    blocks = re.split(r"(?m)(?=^\S)", Path(dump).read_text())
    return {block.splitlines()[0]: block for block in blocks if block}


def find(procs, dump, cls, method):
    found = [b for name, b in procs.items() if f".{cls}.{method}" in name]
    assert len(found) == 1, (dump, cls, method, len(found))
    return found[0]


def translation_unit(block):
    return re.search(r"; translation_unit= (\S+)", block).group(1)


# the fixture's premise: the capture of NativeCaller.java alone knows NativeMethods from the
# classpath only
app = procedures(sys.argv[1])
for method in CAPTURED:
    block = find(app, sys.argv[1], "NativeMethods", method)
    assert translation_unit(block) == "DUMMY", (method, block)

for dump in sys.argv[3:]:
    procs = procedures(dump)
    for method, kind in CAPTURED.items():
        block = find(procs, dump, "NativeMethods", method)
        assert translation_unit(block) == "NativeMethods.java", (dump, method, block)
        assert ("; is_native= true" in block) == (kind == "native"), (dump, method, block)
        assert ("; is_abstract= true" in block) == (kind == "abstract"), (dump, method, block)
        assert ("defined: true" in block) == (kind == "defined"), (dump, method, block)
    for method in CLASSPATH_ONLY:
        block = find(procs, dump, "ClasspathDeclarations", method)
        assert translation_unit(block) == "DUMMY", (dump, method, block)

# the classpath rows record from the bytecode which methods are native
for method, kind in CAPTURED.items():
    block = find(app, sys.argv[1], "NativeMethods", method)
    assert ("; is_native= true" in block) == (kind == "native"), ("classpath", method, block)

issues = json.loads(Path(sys.argv[2]).read_text())
assert sorted((i["bug_type"], i["procedure"].split("(")[0].split(".")[-1]) for i in issues) == [
    ("NULLPTR_DEREFERENCE", "nullCallerBad"),
    ("NULLPTR_DEREFERENCE", "nullControlBad"),
], issues
print(f"PASS: captured declarations kept in {len(sys.argv) - 3} combined captures, two controls")
