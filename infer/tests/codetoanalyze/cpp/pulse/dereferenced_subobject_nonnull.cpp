/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A lookup returns the address of an entry it has dereferenced, and a wrapper tests that address
// for null. The entry is an element of an array (or a field) of an object whose own address was
// checked first, so it cannot be null: the wrapper's null branch is infeasible, wherever the object
// came from, and must not become a null dereference in the wrapper's callers.

#include <cstdint>
#include <cstring>

namespace dereferenced_subobject_nonnull {

constexpr uint64_t kQuiet = 0x7FF8000000000000ULL;
constexpr uint64_t kTagBits = 0x0007800000000000ULL;
constexpr uint64_t kLow47 = 0x00007FFFFFFFFFFFULL;
constexpr uint64_t kTop = 0x8000000000000000ULL;
constexpr uint64_t kTagNone = 0x0000800000000000ULL;
constexpr uint64_t kTagRecord = 0x0002800000000000ULL;

struct Name {
  const char* data;
  uint32_t length;
  uint32_t hash;
};

struct Entry {
  Name name;
  uint64_t bits;
};

// the entry count bounds every lookup into the backing array
struct Record {
  Entry* entries;
  uint16_t count;
};

uint32_t hash_of(const char* s, uint32_t length) {
  uint32_t h = 2166136261u;
  for (uint32_t i = 0; i < length; ++i) {
    h ^= static_cast<uint32_t>(s[i]);
    h *= 16777619u;
  }
  return h;
}

// a NaN-boxed value: a record pointer is unpacked from the low 47 bits and the sign bit
class Cell {
 public:
  Cell() : bits_(kQuiet | kTagNone) {}
  static Cell none() {
    Cell c;
    c.bits_ = kQuiet | kTagNone | 1;
    return c;
  }
  static Cell from_bits(uint64_t b) {
    Cell c;
    c.bits_ = b;
    return c;
  }
  bool is_record() const {
    return (bits_ & (kQuiet | kTagBits)) == (kQuiet | kTagRecord);
  }
  Record* as_record() const {
    return reinterpret_cast<Record*>((bits_ & kLow47) | ((bits_ & kTop) >> 16));
  }
  uint64_t raw() const { return bits_; }

 private:
  uint64_t bits_;
};

const Entry* find(const Record* r, const Name& key) {
  for (uint16_t i = 0; i < r->count; ++i) {
    const Entry& e = r->entries[i];
    if (e.name.hash == key.hash && e.name.length == key.length &&
        (e.name.data == key.data ||
         std::memcmp(e.name.data, key.data, key.length) == 0)) {
      return &e;
    }
  }
  return nullptr;
}

Cell get(const Record* r, const char* name) {
  uint32_t length = static_cast<uint32_t>(std::strlen(name));
  Name key{name, length, hash_of(name, length)};
  const Entry* e = find(r, key);
  return e ? Cell::from_bits(e->bits) : Cell::none();
}

Cell field(Cell v, const char* name) {
  return v.is_record() ? get(v.as_record(), name) : Cell::none();
}

Cell unknown_document(const char* slot); // no body: an unknown call

struct Source {
  virtual ~Source() = default;
  virtual Cell document(const char* slot) = 0;
};

uint64_t field_of_unknown_result_ok() {
  return field(unknown_document("slot"), "set").raw();
}

uint64_t field_of_virtual_result_ok(Source& source) {
  return field(source.document("slot"), "set").raw();
}

uint64_t field_of_field_of_unknown_result_ok() {
  return field(field(unknown_document("slot"), "owner"), "id").raw();
}

uint64_t unknown_bits(); // no body
Record* unknown_record(); // no body

uint64_t get_on_offset_bits_ok() {
  return get(reinterpret_cast<Record*>(unknown_bits() + 16), "a").raw();
}

uint64_t get_on_offset_bits_plus_zero_ok() {
  unsigned zero = 0u;
  return get(reinterpret_cast<Record*>(unknown_bits() + 16 + zero), "a").raw();
}

uint64_t get_on_next_record_ok() { return get(unknown_record() + 1, "a").raw(); }

uint64_t get_on_next_record_plus_zero_ok() {
  unsigned zero = 0u;
  return get(unknown_record() + 1 + zero, "a").raw();
}

// true positives: a real missing entry, and a record that claims an entry it has no storage for

uint64_t missing_entry_through_offset_bad() {
  Name key{"a", 1, hash_of("a", 1)};
  return find(reinterpret_cast<Record*>(unknown_bits() + 16), key)->bits;
}

bool record_without_storage_bad() {
  Record r{nullptr, 1};
  Name key{"a", 1, hash_of("a", 1)};
  return find(&r, key) != nullptr;
}

// the entry pointer stored in an object is its contents, not an address within it: it can be null
struct Holder {
  Entry* one;
};

uint64_t one_bits(const Holder* h) {
  uint64_t bits = h->one->bits;
  return h->one ? bits : 0;
}

uint64_t stored_null_entry_bad() {
  Holder h{nullptr};
  return one_bits(&h);
}

// a null or a constant address computed from other constants is still dereferenced; `count`
// supplies the constant those reports name as the source

int narrowed_to_null_bad(int n) {
  int count = 0;
  uint32_t bits = 0x100;
  uint8_t low = static_cast<uint8_t>(bits);
  return *reinterpret_cast<int*>(static_cast<uintptr_t>(low)) + count + n;
}

int masked_to_null_bad(int n) {
  int count = 0;
  uintptr_t bits = 0x100;
  return *reinterpret_cast<int*>(bits & 0xFF) + count + n;
}

int masked_to_constant_address_bad(int n) {
  int count = 4096;
  uintptr_t bits = 0x1100;
  return *reinterpret_cast<int*>((bits & 0xFF00) ^ 0x100) + count + n;
}

int read_constant_address_bad() { return *reinterpret_cast<int*>(4096); }

} // namespace dereferenced_subobject_nonnull
