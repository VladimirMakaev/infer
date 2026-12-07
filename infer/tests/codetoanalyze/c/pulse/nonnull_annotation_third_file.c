/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// These declarations say nothing about nullability; nonnull_annotation.c and
// nonnull_annotation_other_file.c declare the same functions with it.

// declared nonnull in nonnull_annotation.c only
void declared_nonnull_in_one_file(const char* p);

void null_to_nonnull_declared_elsewhere_bad(void) {
  const char* s = 0;
  declared_nonnull_in_one_file(s);
}

// declared nullable in one file and nonnull in the other
void conflicting_nullability(const char* p);

void null_to_conflicting_nullability_declared_elsewhere_ok(void) {
  const char* s = 0;
  conflicting_nullability(s);
}

// the result is declared nonnull in one file and nullable in the other: it may
// be null
char* conflicting_return_nullability(int n);

void deref_conflicting_return_declared_elsewhere_bad(void) {
  char* p = conflicting_return_nullability(1);
  *p = 0;
}

void deref_conflicting_return_declared_elsewhere_checked_ok(void) {
  char* p = conflicting_return_nullability(1);
  if (p) {
    *p = 0;
  }
}
