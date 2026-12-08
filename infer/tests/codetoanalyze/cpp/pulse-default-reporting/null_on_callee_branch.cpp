/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A callee that writes through its pointer on its own null branch is reported there only as
// COMPARED_TO_NULL_AND_DEREFERENCED, which ordinary runs filter out: the caller's row is the only
// diagnostic of the path, however the callee spells its null.

namespace null_on_callee_branch {

unsigned long input_bits();

void write_value(int* value) { *value = 1; }

void write_if_null_forwarded(int* value) {
  if (value == nullptr) {
    write_value(value);
  }
}

bool write_if_null_forwarded_bad() {
  int* unrelated = nullptr;
  int* value = reinterpret_cast<int*>(input_bits() & 255);
  write_if_null_forwarded(value);
  return unrelated == nullptr;
}

// normalizing a null pointer leaves the value unchanged
void write_if_null_normalized(int* value) {
  if (value == nullptr) {
    value = nullptr;
    write_value(value);
  }
}

bool write_if_null_normalized_bad() {
  int* unrelated = nullptr;
  int* value = reinterpret_cast<int*>(input_bits() & 255);
  write_if_null_normalized(value);
  return unrelated == nullptr;
}

struct Slot {
  int* value;
  void write_normalized() {
    if (value == nullptr) {
      value = nullptr;
      write_value(value);
    }
  }
};

bool write_null_member_bad() {
  int* unrelated = nullptr;
  Slot slot{reinterpret_cast<int*>(input_bits() & 255)};
  slot.write_normalized();
  return unrelated == nullptr;
}

int clamp(int n) {
  if (n > 0) {
    return n;
  }
  return 0;
}

// the write on the null branch is latent here, under clamp's condition on n, and manifest in a
// caller passing a constant: still COMPARED_TO_NULL_AND_DEREFERENCED, still filtered
void write_if_null_latent(int* value, int n) {
  if (value == nullptr) {
    clamp(n);
    *value = 1;
  }
}

bool latent_compared_bad() {
  int* unrelated = nullptr;
  int* value = reinterpret_cast<int*>(input_bits() & 255);
  write_if_null_latent(value, 5);
  return unrelated == nullptr;
}

// control: the null test is the callee's callee's, so the callee's invalid access is latent and
// the caller reports it
bool is_null(int* p) { return p == nullptr; }

void deref_if_is_null(int* p) {
  if (is_null(p)) {
    *p = 1;
  }
}

bool masked_pointer_to_latent_bad() {
  int* unrelated = nullptr;
  int* p = reinterpret_cast<int*>(input_bits() & 255);
  deref_if_is_null(p);
  return unrelated == nullptr;
}

// A check that logs through a helper dereferencing a null of its own is reported in the callee,
// which ordinary runs show: a caller whose flag is unknown is not blamed for it again when the
// flag, null on that branch, meets an unrelated null of the caller's.

void consume(char c);

void log_failure(const char* tag) { consume(*tag); }

bool unknown_flag();

struct Flagged {
  bool ready;
  void ensure_ready_bad() {
    if (!ready) {
      log_failure(nullptr);
    }
  }
};

bool unknown_flag_with_unrelated_null_ok() {
  int* unrelated = nullptr;
  Flagged flagged;
  flagged.ready = unknown_flag();
  flagged.ensure_ready_bad();
  return unrelated == nullptr;
}

} // namespace null_on_callee_branch
