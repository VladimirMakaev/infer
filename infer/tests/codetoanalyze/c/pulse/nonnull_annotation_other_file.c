/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The functions below are also declared in nonnull_annotation.c, differently.
// Their long parameter names make these declarations the larger ones.

void declared_nonnull_in_one_file(
    const char* destination_buffer_that_the_function_writes_the_result_to);

void call_declared_nonnull_in_one_file_ok(void) {
  declared_nonnull_in_one_file("x");
}

void nonnull_in_different_positions(
    const char* source_buffer_that_the_function_reads_the_input_from,
    const char* destination_buffer_that_the_function_writes_the_result_to)
    __attribute__((nonnull(2)));

void call_nonnull_in_different_positions_ok(void) {
  nonnull_in_different_positions("x", "y");
}

// nonnull_annotation.c declares the parameter nullable
void conflicting_nullability(
    const char* destination_buffer_that_the_function_writes_the_result_to)
    __attribute__((nonnull));

void null_to_conflicting_nullability_in_nonnull_file_bad(void) {
  const char* s = 0;
  conflicting_nullability(s);
}

char* nullable_return_in_one_file(
    int number_of_bytes_that_the_function_allocates_for_the_result);

void call_nullable_return_in_one_file_ok(void) {
  nullable_return_in_one_file(1);
}

// nonnull_annotation.c declares the result nonnull
char* _Nullable conflicting_return_nullability(
    int number_of_bytes_that_the_function_allocates_for_the_result);

void deref_conflicting_return_in_nullable_file_bad(void) {
  char* p = conflicting_return_nullability(1);
  *p = 0;
}

// nonnull_annotation.c declares the parameter nullable through a typedef
void typedef_nullable_declared_nonnull_elsewhere(const char* _Nonnull p);

void null_to_typedef_nullable_in_nonnull_file_bad(void) {
  const char* s = 0;
  typedef_nullable_declared_nonnull_elsewhere(s);
}

int dup(int fd);

// nonnull_annotation.c declares the function as taking the descriptor: that
// declaration is the larger one, by its annotations
void takes_fd_declared_twice(int fd, const char* contents);

void dup_to_takes_fd_declared_twice_also_ok(int fd) {
  takes_fd_declared_twice(dup(fd), "x");
}
