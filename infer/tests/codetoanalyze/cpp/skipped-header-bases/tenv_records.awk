# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Reads `infer debug --source-files --source-files-type-environment` and prints, per source file,
# each record of lib/skipped.h, and the laid out bases of lib/repeated.h, that has an entry of its
# own in the file's type environment, with its fields. An entry is a `class R` line followed by its
# `fields:` line; a record named only in another record's supers has no entry.

/^[^ ]/ { file = $0; candidate = ""; next }

in_fields && /^ *\}/ { print file ": " record " {" fields " }"; in_fields = 0; next }

in_fields {
  line = $0
  sub(/ *<[^>]*> *$/, "", line)
  sub(/^ */, "", line)
  fields = fields " " line ";"
  next
}

candidate != "" && /^ *fields: \{\}/ { print file ": " candidate " { }"; candidate = ""; next }

candidate != "" && /^ *fields: \{/ { record = candidate; fields = ""; in_fields = 1; candidate = ""; next }

{ candidate = "" }

/ class (Header|Impl|Holder|Visitor|Leaf|LeafHolder|EarlierLaidOut|LaterLaidOut) *$/ {
  candidate = $NF
}
