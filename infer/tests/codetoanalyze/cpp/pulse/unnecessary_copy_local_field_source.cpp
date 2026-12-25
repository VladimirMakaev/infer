/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>
#include <string>

// A copy into another object is necessary when its source is read after the
// copy: moving instead would leave the later read with a moved-from object.
// Here the source is a field of a local aggregate, which is read by address,
// without loading or passing the local itself.
namespace unnecessary_copy_local_field_source {

void log(const std::string& s);
void log_code(int code);

struct Result {
  std::string refusal;
  std::string detail;
  int code;

  int read_code() const { return code; }
  void reset_code() { code = 0; }
  void report_code() const { log_code(code); }
  void log_refusal() const { log(refusal); }
  void clear_refusal() { refusal.clear(); }
  void clear_refusal_if(bool reset) {
    if (reset) {
      refusal.clear();
    }
  }
  bool detail_is_empty() const { return detail.empty(); }
  bool refusal_is_empty() const { return refusal.empty(); }
  void exchange_detail(std::string& peer) { detail.swap(peer); }
  void exchange_refusal(std::string& peer) { refusal.swap(peer); }
};

Result apply();
std::string apply_text();

struct Outcome {
  std::string refusal;
};

struct Preview {
  std::string refusal;
};

struct Wrapper {
  Result inner;
};

// a hand-written assignment that reads and keeps the old value
struct Text {
  std::string value;

  Text& operator=(int) {
    log(value);
    return *this;
  }
};

struct Owner {
  Text field;
};

struct Pair {
  std::string items[2];
};

Wrapper apply_wrapped();
Owner apply_owner();
Pair apply_pair();
void done(const Outcome& outcome);
void done_owner(const Owner& owner);
void open_preview(const Preview& preview);
void consume_text(Text text);
void take_text(Text&& text);
void log_pointer(const std::string* s);
void log_size(std::size_t size);
void log_result(const Result& result);
void consume(std::string s);
void take(std::string&& s);
void record_capacity(std::size_t capacity);

std::size_t size_at(std::uintptr_t address) {
  return reinterpret_cast<const std::string*>(address)->size();
}

// reads `code` and, through the integer, whatever `address` points to
std::size_t code_plus_size_at(const Result& result, std::uintptr_t address) {
  return result.code + size_at(address);
}

int code_plus(const Result& result, int number) { return result.code + number; }

std::size_t size_of_moved(std::string&& text) { return text.size(); }

void assign_field_of_returned_local_read_later_ok() {
  Result result = apply();
  Outcome outcome;
  outcome.refusal = result.refusal;
  log(result.refusal);
  done(outcome);
}

void init_from_field_of_returned_local_read_later_ok() {
  Result result = apply();
  Outcome outcome{result.refusal};
  log(result.refusal);
  done(outcome);
}

void assign_field_of_constructed_local_read_later_ok() {
  Result result{"none", "", 0};
  Outcome outcome;
  outcome.refusal = result.refusal;
  log(result.refusal);
  done(outcome);
}

// nothing reads `result.refusal` after the copy
void assign_field_of_returned_local_bad() {
  Result result = apply();
  Outcome outcome;
  outcome.refusal = result.refusal;
  done(outcome);
}

void assign_returned_local_read_later_ok() {
  std::string text = apply_text();
  Outcome outcome;
  outcome.refusal = text;
  log(text);
  done(outcome);
}

// the increment keeps the parameter from being reported as const-refable
void assign_field_of_parameter_read_later_ok(Result result) {
  result.code++;
  Outcome outcome;
  outcome.refusal = result.refusal;
  log(result.refusal);
  done(outcome);
}

void assign_field_of_parameter_bad(Result result) {
  result.code++;
  Outcome outcome;
  outcome.refusal = result.refusal;
  done(outcome);
}

// The first copy is read again on both branches, so it is needed. The copy
// into the preview is the last use of the field: it is reported.
void copy_again_or_read_on_both_branches_bad(bool created) {
  Result result = apply();
  Outcome outcome;
  outcome.refusal = result.refusal;
  if (created) {
    Preview preview;
    preview.refusal = result.refusal;
    open_preview(preview);
  } else {
    log(result.refusal);
  }
  done(outcome);
}

void last_use_on_one_branch_bad(bool created) {
  Result result = apply();
  Outcome outcome;
  if (created) {
    Preview preview;
    preview.refusal = result.refusal;
    open_preview(preview);
  }
  done(outcome);
}

void copy_then_whole_local_read_ok() {
  Result result = apply();
  Outcome outcome;
  outcome.refusal = result.refusal;
  log_result(result);
  done(outcome);
}

// moving `result.refusal` leaves its sibling fields intact
void copy_then_sibling_field_read_bad() {
  Result result = apply();
  Outcome outcome;
  outcome.refusal = result.refusal;
  log(result.detail);
  done(outcome);
}

void copy_then_scalar_field_read_bad() {
  Result result = apply();
  Outcome outcome;
  outcome.refusal = result.refusal;
  log_code(result.code);
  done(outcome);
}

void copy_then_method_on_field_ok() {
  Result result = apply();
  Outcome outcome;
  outcome.refusal = result.refusal;
  log_size(result.refusal.size());
  done(outcome);
}

void copy_then_field_moved_ok() {
  Result result = apply();
  Outcome outcome;
  outcome.refusal = result.refusal;
  consume(std::move(result.refusal));
  done(outcome);
}

void read_before_copy_bad() {
  Result result = apply();
  log(result.refusal);
  Outcome outcome;
  outcome.refusal = result.refusal;
  done(outcome);
}

void read_on_other_branch_bad(bool b) {
  Result result = apply();
  if (b) {
    Outcome outcome;
    outcome.refusal = result.refusal;
    done(outcome);
  } else {
    log(result.refusal);
  }
}

void intermediate_then_field_read_ok() {
  Result result = apply();
  consume(result.refusal);
  log(result.refusal);
}

void intermediate_last_use_bad() {
  Result result = apply();
  consume(result.refusal);
}

// the assignment reuses the buffer that a move into the intermediate would take
// away, and the later move hands that buffer on
void intermediate_then_reassign_then_moved_ok() {
  Result result = apply();
  consume(result.refusal);
  result.refusal = "retry";
  take(std::move(result.refusal));
}

void intermediate_then_reassign_on_one_branch_then_moved_ok(bool retry) {
  Result result = apply();
  consume(result.refusal);
  if (retry) {
    result.refusal = "retry";
  }
  take(std::move(result.refusal));
}

void nested_field_then_read_ok() {
  Wrapper wrapper = apply_wrapped();
  Outcome outcome;
  outcome.refusal = wrapper.inner.refusal;
  log(wrapper.inner.refusal);
  done(outcome);
}

void copy_then_read_through_reference_ok() {
  Result result = apply();
  const std::string& alias = result.refusal;
  Outcome outcome;
  outcome.refusal = result.refusal;
  log(alias);
  done(outcome);
}

void copy_then_read_through_pointer_ok() {
  Result result = apply();
  const std::string* pointer = &result.refusal;
  Outcome outcome;
  outcome.refusal = result.refusal;
  log_pointer(pointer);
  done(outcome);
}

// the read after the assignment sees the new value, not the copied one
void copy_then_reassign_then_read_bad() {
  Result result = apply();
  Outcome outcome;
  outcome.refusal = result.refusal;
  result.refusal = "retry";
  log(result.refusal);
  done(outcome);
}

void reassign_on_one_branch_then_read_ok(bool retry) {
  Result result = apply();
  Outcome outcome;
  outcome.refusal = result.refusal;
  if (retry) {
    result.refusal = "retry";
  }
  log(result.refusal);
  done(outcome);
}

void copy_then_clear_then_read_bad() {
  Result result = apply();
  Outcome outcome;
  outcome.refusal = result.refusal;
  result.refusal.clear();
  log(result.refusal);
  done(outcome);
}

// the compiler-generated assignment replaces every field of the enclosing object
void copy_then_reassign_enclosing_then_read_bad() {
  Wrapper wrapper = apply_wrapped();
  Outcome outcome;
  outcome.refusal = wrapper.inner.refusal;
  wrapper.inner = apply();
  log(wrapper.inner.refusal);
  done(outcome);
}

// the method reads only another field of the enclosing object
void copy_then_method_reading_sibling_bad() {
  Wrapper wrapper = apply_wrapped();
  Outcome outcome;
  outcome.refusal = wrapper.inner.refusal;
  log_code(wrapper.inner.read_code());
  done(outcome);
}

void copy_then_method_reading_field_ok() {
  Wrapper wrapper = apply_wrapped();
  Outcome outcome;
  outcome.refusal = wrapper.inner.refusal;
  wrapper.inner.log_refusal();
  done(outcome);
}

// the method only writes another field of the enclosing object
void copy_then_method_writing_sibling_bad() {
  Wrapper wrapper = apply_wrapped();
  Outcome outcome;
  outcome.refusal = wrapper.inner.refusal;
  wrapper.inner.reset_code();
  done(outcome);
}

// the method only passes another field, a number, to another function
void copy_then_method_passing_sibling_bad() {
  Wrapper wrapper = apply_wrapped();
  Outcome outcome;
  outcome.refusal = wrapper.inner.refusal;
  wrapper.inner.report_code();
  done(outcome);
}

// the method only clears the copied field, so the read sees the new value
void copy_then_method_clearing_field_then_read_bad() {
  Wrapper wrapper = apply_wrapped();
  Outcome outcome;
  outcome.refusal = wrapper.inner.refusal;
  wrapper.inner.clear_refusal();
  log(wrapper.inner.refusal);
  done(outcome);
}

void copy_then_method_clearing_field_on_one_path_then_read_ok(bool reset) {
  Wrapper wrapper = apply_wrapped();
  Outcome outcome;
  outcome.refusal = wrapper.inner.refusal;
  wrapper.inner.clear_refusal_if(reset);
  log(wrapper.inner.refusal);
  done(outcome);
}

// clear() keeps the buffer, whose capacity is observed and then handed on: a
// move into the intermediate would take that buffer away
void intermediate_then_clear_then_capacity_read_then_moved_ok() {
  Result result = apply();
  result.refusal.reserve(4096);
  consume(result.refusal);
  result.refusal.clear();
  record_capacity(result.refusal.capacity());
  take(std::move(result.refusal));
}

// FP: clear() keeps the buffer, whose capacity is then observed; only a later
// move, not a later read, is taken to depend on what an overwrite keeps
void FP_copy_then_clear_then_capacity_read_ok() {
  Result result = apply();
  result.refusal.reserve(4096);
  Outcome outcome;
  outcome.refusal = result.refusal;
  result.refusal.clear();
  record_capacity(result.refusal.capacity());
  done(outcome);
}

// the helper reads the copied field through an address carried by an integer
void intermediate_then_read_through_integer_address_then_moved_ok() {
  Wrapper wrapper = apply_wrapped();
  auto address = reinterpret_cast<std::uintptr_t>(&wrapper.inner.refusal);
  consume(wrapper.inner.refusal);
  log_size(code_plus_size_at(wrapper.inner, address));
  wrapper.inner.refusal.clear();
  take(std::move(wrapper.inner.refusal));
}

void copy_then_read_through_integer_address_then_copy_again_ok() {
  Wrapper wrapper = apply_wrapped();
  Outcome outcome;
  auto address = reinterpret_cast<std::uintptr_t>(&wrapper.inner.refusal);
  outcome.refusal = wrapper.inner.refusal;
  log_size(code_plus_size_at(wrapper.inner, address));
  wrapper.inner.refusal.clear();
  outcome.refusal = wrapper.inner.refusal;
  log(wrapper.inner.refusal);
  done(outcome);
}

// an ordinary number passed next to the enclosing object reads nothing
void copy_then_call_with_number_bad() {
  Wrapper wrapper = apply_wrapped();
  Outcome outcome;
  outcome.refusal = wrapper.inner.refusal;
  log_code(code_plus(wrapper.inner, 7));
  done(outcome);
}

// the method only asks whether another field is empty
void copy_then_method_checking_sibling_bad() {
  Wrapper wrapper = apply_wrapped();
  Outcome outcome;
  outcome.refusal = wrapper.inner.refusal;
  log_code(wrapper.inner.detail_is_empty());
  done(outcome);
}

void copy_then_method_checking_field_ok() {
  Wrapper wrapper = apply_wrapped();
  Outcome outcome;
  outcome.refusal = wrapper.inner.refusal;
  log_code(wrapper.inner.refusal_is_empty());
  done(outcome);
}

// the method only swaps another field with a separate string
void copy_then_method_swapping_sibling_bad() {
  Wrapper wrapper = apply_wrapped();
  Outcome outcome;
  std::string peer = apply_text();
  outcome.refusal = wrapper.inner.refusal;
  wrapper.inner.exchange_detail(peer);
  log(peer);
  done(outcome);
}

void copy_then_method_swapping_field_ok() {
  Wrapper wrapper = apply_wrapped();
  Outcome outcome;
  std::string peer = apply_text();
  outcome.refusal = wrapper.inner.refusal;
  wrapper.inner.exchange_refusal(peer);
  log(peer);
  done(outcome);
}

// FN: the later move only reads the size of the cleared field, so moving into
// the intermediate would be safe, but an assignment or clear() is not taken to
// end the copy's claim on what a later move hands on (the capacity survives)
void FN_intermediate_then_clear_then_moved_to_size_reader_bad() {
  Result result = apply();
  consume(result.refusal);
  result.refusal.clear();
  log_size(size_of_moved(std::move(result.refusal)));
}

void copy_then_custom_assignment_ok() {
  Owner owner = apply_owner();
  Owner copy;
  copy.field = owner.field;
  owner.field = 0;
  done_owner(copy);
}

// the later move moves the value the custom assignment kept
void intermediate_then_custom_assignment_then_moved_ok() {
  Owner owner = apply_owner();
  consume_text(owner.field);
  owner.field = 0;
  take_text(std::move(owner.field));
}

// assigned before the second copy and the read: only the second copy is read
void reassign_then_copy_into_other_field_bad() {
  Result result = apply();
  Outcome outcome;
  Preview preview;
  outcome.refusal = result.refusal;
  result.refusal = "retry";
  preview.refusal = result.refusal;
  log(result.refusal);
  done(outcome);
  open_preview(preview);
}

void reassign_then_copy_into_same_field_bad() {
  Result result = apply();
  Outcome first;
  Outcome second;
  first.refusal = result.refusal;
  result.refusal = "retry";
  second.refusal = result.refusal;
  log(result.refusal);
  done(first);
  done(second);
}

// the read comes first in the source but runs after the copy
void read_reached_by_jump_ok() {
  Result result = apply();
  Outcome outcome;
  goto copy;
read:
  log(result.refusal);
  done(outcome);
  return;
copy:
  outcome.refusal = result.refusal;
  goto read;
}

// the same, and then the field is assigned and copied into a field of the same
// name again
void read_reached_by_jump_then_reassign_then_copy_again_ok() {
  Result result = apply();
  Outcome first;
  Outcome second;
  goto copy;
read:
  log(result.refusal);
  goto reassign;
copy:
  first.refusal = result.refusal;
  goto read;
reassign:
  result.refusal = "retry";
  second.refusal = result.refusal;
  log(result.refusal);
  done(first);
  done(second);
}

// only the path that copies into the preview reads the field again
void copy_on_each_branch_read_on_one_bad(bool into_outcome) {
  Result result = apply();
  Outcome outcome;
  Preview preview;
  if (into_outcome) {
    outcome.refusal = result.refusal;
  } else {
    preview.refusal = result.refusal;
  }
  if (!into_outcome) {
    log(result.refusal);
  }
  done(outcome);
  open_preview(preview);
}

// FP: a read through pointer arithmetic from another element is not seen
void FP_copy_then_read_through_pointer_arithmetic_ok() {
  Pair pair = apply_pair();
  const std::string* second = &pair.items[1];
  Outcome outcome;
  outcome.refusal = pair.items[0];
  log_pointer(second - 1);
  done(outcome);
}

// FN: assigning the whole local is a call taking it, a use like any other; only
// an assignment to a part of it is known to overwrite what was copied
void FN_copy_then_reassign_whole_local_then_read_bad() {
  Result result = apply();
  Outcome outcome;
  outcome.refusal = result.refusal;
  result = apply();
  log(result.refusal);
  done(outcome);
}

} // namespace unnecessary_copy_local_field_source
