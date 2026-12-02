# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Regenerates the committed OCaml code from the .proto files; needs ocaml-protoc 4.1 on PATH. Only
# the encoders are generated: rows are decoded by IRCodecDirect, straight into Infer's values.
PROTOS = capture_typ capture_procname capture_sil capture_row

.PHONY: all
all:
	$(foreach p,$(PROTOS),ocaml-protoc --binary --encode-only --ml_out . $(p).proto &&) true
	# Every text field of the schema is [bytes]: Infer's strings (C string literals, identifiers,
	# paths) are arbitrary bytes, which a standard protobuf reader refuses in a [string] field. The
	# wire encoding of [bytes] and [string] is the same, so the generated OCaml represents them as
	# [string], as Infer's values do, and no conversion copies them.
	sed -i -E 's/Pbrt\.(Decoder|Encoder)\.bytes\b/Pbrt.\1.string/g; s/Bytes\.create 0/""/g; s/\bbytes\b/string/g' \
	  $(foreach p,$(PROTOS),$(p).ml $(p).mli)
