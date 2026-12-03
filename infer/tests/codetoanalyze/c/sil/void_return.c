/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Every block that flows into the SIL exit node is printed with a ret
// terminator, so a procedure without a return value still reaches the exit of
// the procedure re-captured from its Textual. The dump of this file is also
// analysed as codetoanalyze/sil/pulse/roundtrip_void_return.sil, which expects
// the issues below after the round trip. Keep the two copies identical.
//
// A file-static variable keeps its translation unit in its Textual name, so
// that file-statics with the same name in different files stay distinct.

static int* roundtrip_saved;

void roundtrip_save(int* p) { roundtrip_saved = p; }

void roundtrip_set_to_null(int** pp) { *pp = 0; }

void roundtrip_set_to_one(int* p) { *p = 1; }

int roundtrip_deref_after_set_to_null_bad(int* p) {
  roundtrip_set_to_null(&p);
  return *p;
}

int roundtrip_deref_other_ok(int* p, int* q) {
  roundtrip_set_to_null(&q);
  return *p;
}

int roundtrip_value_after_set_to_one_ok(int* p) {
  roundtrip_set_to_one(p);
  return 10 / *p;
}

// two exits: an early return and the end of the procedure
void roundtrip_null_unless_zero(int* c, int** pp) {
  if (c == 0) {
    return;
  }
  *pp = 0;
}

int roundtrip_deref_after_fallthrough_bad(int* c, int* p) {
  *c = 1;
  roundtrip_null_unless_zero(c, &p);
  return *p;
}

int roundtrip_deref_after_early_return_ok(int* p) {
  roundtrip_null_unless_zero(0, &p);
  return *p;
}

int roundtrip_direct_null_deref_bad(int* p) {
  p = 0;
  return *p;
}
