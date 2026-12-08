/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <string>

// A copy whose source is a field of a local, followed by a call that can see the value of that
// same field: moving instead of copying could change what the call sees, so the copy is needed.
// The _bad controls see nothing the move changes: another field, nothing at all, the field only
// before the copy or after it was overwritten, a non-const call that only writes, or a call that
// cannot see the value (a body that ignores it or compares its address, a value-independent
// member), or a read of the other source of a conditional copy.

namespace copy_field_source_read_after {

struct Tagged {
  std::string text;
  int tag;
};

struct Attempt {
  std::string output;
  int code;
  Tagged tagged;
};

Attempt run();
void log(const std::string& s);
void take(std::string s);
void modify(std::string& s);
void ignore(const std::string&) {}
bool is_at(const std::string* p, const void* address) { return p == address; }
void take_modify(std::string s) { s = "different"; }
void reset(std::string& s) { s.clear(); }
void retag(Tagged& t) { t.tag = 0; }

void observe_pointer(std::string* s);
void forward_to_ignore(const std::string& s) { ignore(s); }
void ignore_via_two(const std::string& s) { forward_to_ignore(s); }
void ignore_via_three(const std::string& s) { ignore_via_two(s); }
void log_via_one(const std::string& s) { log(s); }
void log_via_two(const std::string& s) { log_via_one(s); }
void log_via_three(const std::string& s) { log_via_two(s); }
void log_via_four(const std::string& s) { log_via_three(s); }
const std::string* address_of(const std::string& s) { return &s; }
void address_only(std::string& s) { static_cast<void>(std::addressof(s)); }

bool reset_then_check(std::string& s) {
  s.clear();
  return s.empty();
}

bool check_then_reset(std::string& s) {
  bool empty = s.empty();
  s.clear();
  return empty;
}

bool rebind_then_check(const std::string* s) {
  std::string fresh;
  s = &fresh;
  return s->empty();
}

bool check_then_rebind(const std::string* s) {
  bool empty = s->empty();
  std::string fresh;
  s = &fresh;
  return empty && s->empty();
}

// bodies that only hand the reference on to code without a body
void forward_fourth(std::string& s) { modify(s); }
void forward_third(std::string& s) { forward_fourth(s); }
void forward_second(std::string& s) { forward_third(s); }
void forward_first(std::string& s) { forward_second(s); }

// formatting in the style of a header-only library: the arguments are deduced forwarding
// references, each handed to a value constructor, and the values go to a function without a body
struct FormatValue {
  const char* data;
  size_t size;
  FormatValue(const std::string& s) : data(s.data()), size(s.size()) {}
  FormatValue(int i) : data(nullptr), size(i) {}
};
std::string vformat_message(const char* format, const FormatValue* values, size_t count);
template <typename... T>
std::string format_message(const char* format, T&&... args) {
  FormatValue values[] = {FormatValue(args)...};
  return vformat_message(format, values, sizeof...(T));
}

struct Holder {
  std::string result_;
  std::string other_;
  Tagged tagged_;

  void const_ref_read_after_field_copy_ok() {
    Attempt last = run();
    result_ = last.output;
    log(last.output);
  }

  void copy_constructed_after_field_copy_ok() {
    Attempt last = run();
    result_ = last.output;
    std::string captured = last.output;
    modify(captured);
  }

  bool const_method_after_field_copy_ok() {
    Attempt last = run();
    result_ = last.output;
    return last.output.empty();
  }

  bool loop_field_copy_then_read_ok() {
    Attempt last;
    while (true) {
      last = run();
      if (last.code == 0) {
        result_ = last.output;
        log(last.output);
        return true;
      }
    }
  }

  // both copies are needed: the second one reads the field after the first, and the log after
  // both
  void second_field_copy_then_read_ok() {
    Attempt last = run();
    result_ = last.output;
    other_ = last.output;
    log(last.output);
  }

  // the assignment copy is needed, since the argument's copy reads the field after it; the
  // argument's copy is the field's last use and is reported
  void field_copy_then_last_use_by_value_bad() {
    Attempt last = run();
    result_ = last.output;
    take(last.output);
  }

  int other_field_read_after_field_copy_bad() {
    Attempt last = run();
    result_ = last.output;
    return last.code;
  }

  void same_field_of_another_local_read_bad() {
    Attempt last = run();
    Attempt other = run();
    result_ = last.output;
    log(other.output);
  }

  void nothing_read_after_field_copy_bad() {
    Attempt last = run();
    result_ = last.output;
  }

  void read_before_field_copy_only_bad() {
    Attempt last = run();
    log(last.output);
    result_ = last.output;
  }

  void overwritten_before_read_bad() {
    Attempt last = run();
    result_ = last.output;
    last.output = "fresh";
    log(last.output);
  }

  void cleared_after_field_copy_bad() {
    Attempt last = run();
    result_ = last.output;
    last.output.clear();
  }

  // the read sees what was written through the pointer, not the copied value
  void written_through_pointer_before_read_bad() {
    Attempt last = run();
    std::string* output = &last.output;
    result_ = last.output;
    *output = "fresh";
    log(last.output);
  }

  // only the path that did not copy into the field reads it
  void read_only_on_path_without_field_copy_bad(bool copy_into_field) {
    Attempt last = run();
    log(last.output);
    std::string kept;
    if (copy_into_field) {
      result_ = last.output;
    } else {
      kept = last.output;
    }
    if (!copy_into_field) {
      log(last.output);
    }
    modify(kept);
  }

  // calls that cannot see the value of the field
  void ignored_after_field_copy_bad() {
    Attempt last = run();
    result_ = last.output;
    ignore(last.output);
  }

  bool value_independent_member_after_field_copy_bad() {
    Attempt last = run();
    result_ = last.output;
    return last.output.max_size() > 100;
  }

  bool address_compared_after_field_copy_bad(const void* address) {
    Attempt last = run();
    result_ = last.output;
    return is_at(&last.output, address);
  }

  // a copy does not read itself: only the second assignment is the field's last use
  void consecutive_field_copies_bad() {
    Attempt last = run();
    result_ = last.output;
    result_ = last.output;
  }

  // the log reads the field after the conditional copy, not after the last one
  void read_before_last_same_destination_copy_bad(bool copy_first) {
    Attempt last = run();
    if (copy_first) {
      result_ = last.output;
    }
    log(last.output);
    result_ = last.output;
  }

  // only the copy on the branch that reads afterwards is needed
  void read_after_one_of_two_branch_copies_bad(bool read) {
    Attempt last = run();
    if (read) {
      result_ = last.output;
    } else {
      result_ = last.output;
    }
    if (read) {
      log(last.output);
    }
  }

  // only the copy followed by the read on its own branch is needed; the copy on the other branch
  // stays a separate site after the paths merge
  void read_inside_one_of_two_branch_copies_bad(bool read) {
    Attempt last = run();
    if (read) {
      result_ = last.output;
      log(last.output);
    } else {
      result_ = last.output;
    }
  }

  // the same with the branches swapped: the first copy is the one nothing reads
  void read_inside_second_of_two_branch_copies_bad(bool copy_only) {
    Attempt last = run();
    if (copy_only) {
      result_ = last.output;
    } else {
      result_ = last.output;
      log(last.output);
    }
  }

  // a non-const reference to a function without a body: it may read the value
  void nonconst_unknown_call_after_field_copy_ok() {
    Attempt last = run();
    result_ = last.output;
    modify(last.output);
  }

  // the formatter gets the field as a non-const reference and hands it on to be read
  void formatted_after_field_copy_ok() {
    Attempt last = run();
    result_ = last.output;
    log(format_message("code {} output '{}'", last.code, last.output));
  }

  void formatted_before_field_copy_only_bad() {
    Attempt last = run();
    log(format_message("code {} output '{}'", last.code, last.output));
    result_ = last.output;
  }

  // bodies that only write through the reference
  void nonconst_writer_after_field_copy_bad() {
    Attempt last = run();
    result_ = last.output;
    reset(last.output);
  }

  void nonconst_store_after_field_copy_bad() {
    Attempt last = run();
    tagged_ = last.tagged;
    retag(last.tagged);
  }

  // bodies handing the reference on are followed up to three deep
  void three_forwarding_bodies_after_field_copy_ok() {
    Attempt last = run();
    result_ = last.output;
    forward_second(last.output);
  }

  // the limit: the fourth body is not followed, so this needed copy is still reported
  void FP_four_forwarding_bodies_after_field_copy_ok() {
    Attempt last = run();
    result_ = last.output;
    forward_first(last.output);
  }

  // the same over two branch copies: both are needed when the read is three bodies down; four
  // bodies down neither is seen, and they give one report, as a single copy would
  void two_branch_copies_then_three_forwarding_bodies_ok(bool flag) {
    Attempt last = run();
    if (flag) {
      result_ = last.output;
    } else {
      result_ = last.output;
    }
    forward_second(last.output);
  }

  void FP_two_branch_copies_then_four_forwarding_bodies_ok(bool flag) {
    Attempt last = run();
    if (flag) {
      result_ = last.output;
    } else {
      result_ = last.output;
    }
    forward_first(last.output);
  }

  // copies of a whole local are outside this rule: one report for both, as before
  void two_branch_copies_of_whole_local_bad(bool flag) {
    std::string last = run().output;
    if (flag) {
      result_ = last;
    } else {
      result_ = last;
    }
  }

  // a const wrapper around a body that ignores the value
  void const_wrapper_ignoring_after_field_copy_bad() {
    Attempt last = run();
    result_ = last.output;
    forward_to_ignore(last.output);
  }

  // three const bodies, the last ignoring the value
  void three_const_bodies_ignoring_after_field_copy_bad() {
    Attempt last = run();
    result_ = last.output;
    ignore_via_two(last.output);
  }

  // the const limit: past three bodies a const access counts as a read, as for code without a
  // body, so a fourth body ignoring the value is not seen
  void FN_four_const_bodies_ignoring_after_field_copy_bad() {
    Attempt last = run();
    result_ = last.output;
    ignore_via_three(last.output);
  }

  // a log line four const bodies down, as formatting into a log does
  void four_const_bodies_logging_after_field_copy_ok() {
    Attempt last = run();
    result_ = last.output;
    log_via_four(last.output);
  }

  // the address comes back and is only compared
  bool returned_address_compared_after_field_copy_bad() {
    Attempt last = run();
    result_ = last.output;
    return address_of(last.output) != &result_;
  }

  void address_only_after_field_copy_bad() {
    Attempt last = run();
    result_ = last.output;
    address_only(last.output);
  }

  // the body clears the value before checking it, so it never sees the copied value; checking
  // first does
  bool reset_then_checked_after_field_copy_bad() {
    Attempt last = run();
    result_ = last.output;
    return reset_then_check(last.output);
  }

  bool checked_then_reset_after_field_copy_ok() {
    Attempt last = run();
    result_ = last.output;
    return check_then_reset(last.output);
  }

  // the body points its parameter at another string before reading through it; reading first
  // sees the copied value
  bool rebound_then_checked_after_field_copy_bad() {
    Attempt last = run();
    result_ = last.output;
    return rebind_then_check(&last.output);
  }

  bool checked_then_rebound_after_field_copy_ok() {
    Attempt last = run();
    result_ = last.output;
    return check_then_rebind(&last.output);
  }

  // a non-const pointer is not a reference: code without a body getting one is not counted
  void nonconst_pointer_unknown_call_after_field_copy_bad() {
    Attempt last = run();
    result_ = last.output;
    observe_pointer(&last.output);
  }

  // a conditional copies from either source at one place: the read of a needs only the copy from
  // a, and the copy from b, dead afterwards, could still be a move
  void ternary_two_sources_bad(bool flag) {
    Attempt a = run();
    Attempt b = run();
    result_ = flag ? a.output : b.output;
    log(a.output);
  }

  void ternary_second_source_read_bad(bool flag) {
    Attempt a = run();
    Attempt b = run();
    result_ = flag ? a.output : b.output;
    log(b.output);
  }
};

// the second copy into another object's fields reads the field after the first one, and the
// emptiness check after both
bool second_copy_into_other_object_then_read_ok(Holder* holder) {
  Attempt last = run();
  holder->result_ = last.output;
  holder->other_ = last.output;
  return last.output.empty();
}

void intermediate_copy_then_field_read_ok() {
  Attempt last = run();
  take(last.output);
  log(last.output);
}

void two_intermediate_copies_then_field_read_ok() {
  Attempt last = run();
  take(last.output);
  take(last.output);
  log(last.output);
}

// the consumer modifies its own copy, not the field, which is then read
bool intermediate_copy_modified_by_consumer_then_read_ok() {
  Attempt last = run();
  take_modify(last.output);
  return last.output.empty();
}

void intermediate_copy_then_other_field_read_bad(int* code) {
  Attempt last = run();
  take(last.output);
  *code = last.code;
}

void intermediate_copy_then_ignored_bad() {
  Attempt last = run();
  take(last.output);
  ignore(last.output);
}

// as for a field, the read of a needs only the intermediate copied from a
void intermediate_ternary_bad(bool flag) {
  Attempt a = run();
  Attempt b = run();
  take(flag ? a.output : b.output);
  log(a.output);
}

} // namespace copy_field_source_read_after
