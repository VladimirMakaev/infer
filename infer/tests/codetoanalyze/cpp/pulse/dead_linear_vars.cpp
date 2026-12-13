/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A value overwritten at every step but computed from the previous one leaves intermediate values
// that callers cannot see. Summaries drop them, and the relation between what callers do see must
// survive.

namespace dead_linear_vars {

struct Counter {
  int count;
};

void bump_twice(Counter* counter) {
  counter->count += 1;
  counter->count += 1;
}

void count_after_two_bumps_bad() {
  Counter counter{0};
  bump_twice(&counter);
  if (counter.count == 2) {
    int* p = nullptr;
    *p = 1;
  }
}

void count_after_two_bumps_ok() {
  Counter counter{0};
  bump_twice(&counter);
  if (counter.count == 1) {
    int* p = nullptr;
    *p = 1;
  }
}

template <int I>
void count_set_fields(const int (&fields)[4], Counter* counter) {
  if (fields[I] != 0) {
    counter->count += 1;
  }
  if constexpr (I + 1 < 4) {
    count_set_fields<I + 1>(fields, counter);
  }
}

void all_fields_counted_bad() {
  int fields[4] = {1, 2, 3, 4};
  Counter counter{0};
  count_set_fields<0>(fields, &counter);
  if (counter.count == 4) {
    int* p = nullptr;
    *p = 1;
  }
}

void all_fields_counted_ok() {
  int fields[4] = {1, 2, 3, 4};
  Counter counter{0};
  count_set_fields<0>(fields, &counter);
  if (counter.count == 3) {
    int* p = nullptr;
    *p = 1;
  }
}

int unknown_value();

// the bound the callee pruned on a value that is not in its precondition must reach callers
int positive_or_one() {
  int x = unknown_value();
  if (x <= 0) {
    return 1;
  }
  return x;
}

void callee_bound_kept_ok() {
  if (positive_or_one() <= 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// A field of a serialized table is found through a table of offsets that starts *data_ bytes
// before the data, and is absent when its offset is 0. The offset is read at a computed address,
// so only the field's address data_ + offset ties it to the input: a test that a field is present
// stays a condition callers can prune, and an error after it stays latent.
struct Table {
  const unsigned char* data_;

  unsigned short field_offset(unsigned short field) const {
    const unsigned char* offsets = data_ - *reinterpret_cast<const int*>(data_);
    unsigned short n = *reinterpret_cast<const unsigned short*>(offsets);
    return field < n ? *reinterpret_cast<const unsigned short*>(offsets + field) : 0;
  }

  unsigned long size() const {
    unsigned short offset = field_offset(30);
    return offset ? *reinterpret_cast<const unsigned long*>(data_ + offset) : 0;
  }

  const int* contents() const {
    unsigned short offset = field_offset(28);
    const unsigned char* p = data_ + offset;
    return offset ? reinterpret_cast<const int*>(p + *reinterpret_cast<const unsigned int*>(p))
                  : nullptr;
  }
};

int absent_contents_bad(const Table& table) { return *table.contents(); }

int absent_contents_after_size_latent(const Table& table) {
  if (table.size() == 0) {
    return 0;
  }
  return *table.contents();
}

bool evaluated_at_compile_time();

void store_packet(float* p);

int* no_value() { return nullptr; }

struct Matrix {
  float data[16];
};

// four packets stored through an unknown function: callers do not see the addresses data+4,
// data+8 and data+12, so they are solved out of the summary
void store_rows(Matrix* result) {
  store_packet(result->data);
  store_packet(result->data + 4);
  store_packet(result->data + 8);
  store_packet(result->data + 12);
}

// data must be 16-aligned unless the code is evaluated at compile time
void check_aligned(const Matrix* m) {
  if (!(evaluated_at_compile_time() || (reinterpret_cast<unsigned long>(m->data) % 16) == 0)) {
    __builtin_trap();
  }
}

void construct(Matrix* m) {
  check_aligned(m);
  store_rows(m);
}

// When the store addresses stayed in the summary, data was (data+12)-12, and the rewrite of
// (x-12)%16 into x made data -12, so the condition of the run-time path was discarded. Now data%16
// stays exact: the run-time path keeps its condition and its error is latent, and the
// compile-time path's error is still reported.
int error_after_construct_bad(Matrix* m) {
  construct(m);
  return *no_value();
}

int error_after_local_construct_bad() {
  Matrix m;
  construct(&m);
  return *no_value();
}

} // namespace dead_linear_vars
