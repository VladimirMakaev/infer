/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <string>

// A copy into another object is necessary when its source is read after the
// copy. The read is seen when the source is a whole local or a field of a
// by-value parameter, but not when it is a field of a local aggregate.
namespace unnecessary_copy_local_field_source {

struct Result {
  std::string refusal;
  int code;
};

Result apply();
std::string apply_text();

struct Outcome {
  std::string refusal;
};

void done(const Outcome& outcome);
void log(const std::string& s);

// FP: `result.refusal` is read after the copy, so the copy cannot be a move
void FP_assign_field_of_returned_local_read_later_ok() {
  Result result = apply();
  Outcome outcome;
  outcome.refusal = result.refusal;
  log(result.refusal);
  done(outcome);
}

// FP: the same with the field copied by aggregate initialization
void FP_init_from_field_of_returned_local_read_later_ok() {
  Result result = apply();
  Outcome outcome{result.refusal};
  log(result.refusal);
  done(outcome);
}

// FP: the same with a local that no call returned
void FP_assign_field_of_constructed_local_read_later_ok() {
  Result result{"none", 0};
  Outcome outcome;
  outcome.refusal = result.refusal;
  log(result.refusal);
  done(outcome);
}

// control: nothing reads `result.refusal` after the copy
void assign_field_of_returned_local_bad() {
  Result result = apply();
  Outcome outcome;
  outcome.refusal = result.refusal;
  done(outcome);
}

// a whole local read after the copy is seen
void assign_returned_local_read_later_ok() {
  std::string text = apply_text();
  Outcome outcome;
  outcome.refusal = text;
  log(text);
  done(outcome);
}

// a field of a by-value parameter read after the copy is seen (the increment
// keeps the parameter from being reported as const-refable)
void assign_field_of_parameter_read_later_ok(Result result) {
  result.code++;
  Outcome outcome;
  outcome.refusal = result.refusal;
  log(result.refusal);
  done(outcome);
}

// control: the same parameter field with no read after the copy
void assign_field_of_parameter_bad(Result result) {
  result.code++;
  Outcome outcome;
  outcome.refusal = result.refusal;
  done(outcome);
}

} // namespace unnecessary_copy_local_field_source
