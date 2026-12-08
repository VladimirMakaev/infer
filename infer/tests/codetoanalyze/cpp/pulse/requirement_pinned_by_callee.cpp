/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A callee's requirement that a value be valid can fail at the call only because the callee's
// precondition makes the caller's value null: Pulse has one null value per state, so the value then
// carries the invalidation of an unrelated null of the caller's. When the callee reported that
// invalid access itself, the caller is not blamed for it again; the caller still reports when a
// value it passed was invalid already, when the callee's issue is latent, and whenever the callee's
// diagnostic is one ordinary runs filter (see cpp/pulse-default-reporting).

namespace requirement_pinned_by_callee {

void consume(char c);

void log_failure(const char* tag) { consume(*tag); }

bool unknown_flag();

// the check fails on the branch where the flag is 0, the state's null, and dereferences a null of
// its own there: reported in the callee
struct Flagged {
  bool ready;
  void ensure_ready_bad() {
    if (!ready) {
      log_failure(nullptr);
    }
  }
  void work() { ensure_ready_bad(); }
};

bool unknown_flag_with_unrelated_null_ok() {
  int* unrelated = nullptr;
  Flagged flagged;
  flagged.ready = unknown_flag();
  flagged.ensure_ready_bad();
  return unrelated == nullptr;
}

bool unknown_flag_two_levels_with_unrelated_null_ok() {
  int* unrelated = nullptr;
  Flagged flagged;
  flagged.ready = unknown_flag();
  flagged.work();
  return unrelated == nullptr;
}

void unknown_flag_without_unrelated_null_ok() {
  Flagged flagged;
  flagged.ready = unknown_flag();
  flagged.ensure_ready_bad();
}

// the caller makes the check fail
void false_flag_bad() {
  Flagged flagged;
  flagged.ready = false;
  flagged.ensure_ready_bad();
}

struct Checked {
  int* resource;
  void log_if_null_bad() {
    if (resource == nullptr) {
      log_failure(nullptr);
    }
  }
};

int null_member_bad() {
  Checked c;
  c.resource = nullptr;
  c.log_if_null_bad();
  return 0;
}

void deref_param(int* p) { *p = 1; }

void caller_passes_null_bad() { deref_param(nullptr); }

void caller_passes_null_variable_bad() {
  int* p = nullptr;
  deref_param(p);
}

void caller_passes_deleted_bad() {
  int* p = new int(0);
  delete p;
  deref_param(p);
}

void deref_on_null_branch_bad(int* p) {
  if (p == nullptr) {
    *p = 1;
  }
}

void caller_passes_null_to_null_branch_bad() { deref_on_null_branch_bad(nullptr); }

bool is_null(int* p) { return p == nullptr; }

void deref_if_is_null(int* p) {
  if (is_null(p)) {
    *p = 1;
  }
}

void caller_passes_null_to_latent_bad() { deref_if_is_null(nullptr); }

// The requirement stays the caller's when the callee dereferences the value it was given, even
// when the caller's value is null only under the callee's precondition: here the callee's branch
// makes the two arguments one value, and one of them was already invalid.

int* nullable_pointer();

void remember_pointer(int*);

int* recall_pointer();

unsigned long random_bits();

void write_if_equal(int* first, int* second) {
  if (first == second) {
    *first = 1;
  }
}

void equal_to_null_bad() { write_if_equal(nullable_pointer(), nullptr); }

void equal_to_null_reversed_bad() { write_if_equal(nullptr, nullable_pointer()); }

void equal_to_deleted_bad() {
  int* p = new int(0);
  remember_pointer(p);
  delete p;
  write_if_equal(recall_pointer(), p);
}

void equal_to_deleted_reversed_bad() {
  int* p = new int(0);
  remember_pointer(p);
  delete p;
  write_if_equal(p, recall_pointer());
}

// ... and when the callee's own diagnostic of the path, COMPARED_TO_NULL_AND_DEREFERENCED here, is
// one ordinary runs filter: the callee writes through the value on its null branch
bool masked_pointer_to_null_branch_bad() {
  int* unrelated = nullptr;
  int* p = reinterpret_cast<int*>(random_bits() & 255);
  deref_on_null_branch_bad(p);
  return unrelated == nullptr;
}

// ... and when the callee's issue is latent: the parse fails for key 0, which the caller keeps
// symbolic, so the issue stays latent here and nothing else reports the path. The shape is a parser
// temporary whose constructor leaves a member null, as in protobuf's TextFormat::Merge.
struct Symbol {
  int* ptr;
  int type() const { return *ptr; }
};

Symbol find_symbol(int key) {
  if (key == 0) {
    return Symbol{nullptr};
  }
  static int storage = 1;
  return Symbol{&storage};
}

struct ParserImpl {
  int* options;
  bool parse(int key) { return find_symbol(key).type() > 0; }
};

struct Parser {
  int* options_;
  Parser() : options_(nullptr) {}
  bool merge_using_impl(int key, ParserImpl* impl) { return impl->parse(key); }
  bool merge(int key) {
    ParserImpl impl{options_};
    return merge_using_impl(key, &impl);
  }
};

bool merge_with_latent_parse_bad(int key) { return Parser().merge(key); }

} // namespace requirement_pinned_by_callee
