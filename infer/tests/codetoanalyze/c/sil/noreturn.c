/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A procedure known not to return is marked .noreturn in Textual, both where
// it is defined and where it is only declared, so that the procedure
// re-captured from its Textual still stops at a call to it. The dump of this
// file is also analysed as codetoanalyze/sil/pulse/roundtrip_noreturn.sil,
// which expects the issues below after the round trip. Keep the two copies
// identical.

void __attribute__((noreturn)) roundtrip_fatal(int code);

void roundtrip_log(int code);

void __attribute__((noreturn)) roundtrip_die(void) { roundtrip_fatal(1); }

// not marked, but it does not return either: its callers learn it from its
// summary
void roundtrip_calls_fatal(void) { roundtrip_fatal(2); }

void roundtrip_deref_after_declared_noreturn_ok(void) {
  int* p = 0;
  roundtrip_fatal(0);
  *p = 42;
}

void roundtrip_deref_after_defined_noreturn_ok(void) {
  int* p = 0;
  roundtrip_die();
  *p = 42;
}

void roundtrip_deref_after_call_to_noreturn_ok(void) {
  int* p = 0;
  roundtrip_calls_fatal();
  *p = 42;
}

void roundtrip_deref_after_returning_call_bad(void) {
  int* p = 0;
  roundtrip_log(0);
  *p = 42;
}
