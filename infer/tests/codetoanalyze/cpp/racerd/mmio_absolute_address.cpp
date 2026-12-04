/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Firmware reaches a memory-mapped register through an address built from
// constants alone. There is no variable anywhere in the address, so the store
// has no access path; it used to abort the analysis of the whole file.

#include <cstdint>
#include <mutex>

#define REG32(addr) (*(volatile std::uint32_t*)(addr))
#define BASE 0x40100000u
#define OTHER 0x40200000u

namespace mmio_absolute_address {

void write_reg_ok(std::uint32_t v) { REG32(BASE + 0x2004u) = v; }

std::uint32_t read_reg_ok() { return REG32(BASE + 0x2008u); }

void set_bits_ok(std::uint32_t mask) { REG32(BASE + 0x200cu) |= mask; }

// a literal address, with no arithmetic to see through
void write_literal_ok(std::uint32_t v) { REG32(0x40103000u) = v; }

void write_nested_ok(std::uint32_t v) { REG32(BASE + 0x1000u + 0x14u) = v; }

void write_indexed_ok(std::uint32_t i, std::uint32_t v) {
  ((volatile std::uint32_t*)BASE)[i] = v;
}

struct Registers {
  std::uint32_t control;
  std::uint32_t status;
};

void write_field_ok(std::uint32_t v) {
  ((volatile Registers*)BASE)->control = v;
}

std::uint32_t read_field_ok() { return ((volatile Registers*)BASE)->status; }

// The same register from two functions, neither holding a lock. A register is
// device state rather than a field of an object, so this is not reported.
void same_register_write_ok(std::uint32_t v) { REG32(BASE + 0x3000u) = v; }

std::uint32_t same_register_read_ok() { return REG32(BASE + 0x3000u); }

void other_register_write_ok(std::uint32_t v) { REG32(OTHER + 0x3000u) = v; }

// A control, so that the file is not silent for the wrong reason: an ordinary
// race in the same translation unit is still reported.
class Counter {
 public:
  void increment_ok() {
    std::lock_guard<std::mutex> guard(mutex_);
    value_++;
  }
  int read_unlocked_bad() { return value_; }

 private:
  std::mutex mutex_;
  int value_ = 0;
};

// An address with no variable in it that is not arithmetic either: a unary
// operator over a constant, the top of the address space written as -PAGE.
void write_negated_ok(std::uint32_t v) { REG32(-0x1000L) = v; }

std::uint32_t read_negated_ok() { return REG32(-0x1000L); }

void set_bits_complemented_ok(std::uint32_t mask) { REG32(~0xfffUL) |= mask; }

void write_field_negated_ok(std::uint32_t v) {
  ((volatile Registers*)(-0x2000L))->control = v;
}

std::uint32_t read_field_negated_ok() {
  return ((volatile Registers*)(-0x2000L))->status;
}

void code_address();

void write_function_address_ok() { REG32(code_address) = 0; }

void write_string_literal_ok() { *(char*)"literal" = 'x'; }

// A pointer kept complemented, to hide it from conservative scanners, and
// stored through after undoing that. Computing the address reads the field
// holding the pointer, so that read without the lock is still a race.
class Disguised {
 public:
  void set(int* p) {
    std::lock_guard<std::mutex> guard(mutex_);
    bits_ = ~reinterpret_cast<std::uintptr_t>(p);
  }

  void store_locked_ok(int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    *reinterpret_cast<int*>(~bits_) = v;
  }

  void store_unlocked_bad(int v) { *reinterpret_cast<int*>(~bits_) = v; }

 private:
  std::mutex mutex_;
  std::uintptr_t bits_ = 0;
};

// A destination computed from the address of one field may be another field:
// this store writes slots_.second. Nothing is attributed to slots_.first, and
// the write to slots_.second cannot be named, so its race goes unreported.
struct Slots {
  int first;
  int second;
};

class ComputedDestination {
 public:
  void write_second_locked(int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    *reinterpret_cast<int*>(
        ~(~reinterpret_cast<std::uintptr_t>(&slots_.first) - sizeof(int))) = v;
  }

  int read_first_unlocked_ok() { return slots_.first; }

  int FN_read_second_unlocked_bad() { return slots_.second; }

 private:
  std::mutex mutex_;
  Slots slots_{};
};

// Computing a destination reads every operand, and each read races with the
// locked writes whatever the store writes.
int storage[3];

class AddressOperands {
 public:
  void set(unsigned a, unsigned b) {
    std::lock_guard<std::mutex> guard(mutex_);
    a_ = a & 1;
    b_ = b & 1;
  }

  void write_unlocked_bad(int v) {
    *reinterpret_cast<int*>(~(~reinterpret_cast<std::uintptr_t>(storage) -
                              (a_ + b_) * sizeof(int))) = v;
  }

 private:
  std::mutex mutex_;
  unsigned a_ = 0;
  unsigned b_ = 0;
};

// A lock reached through a computed address and held around a write in a
// private helper. Only loads go through the computed address, so the stores
// above change nothing here; the helper-lock proof does not follow the lock.
class ComputedLockInHelper {
 public:
  explicit ComputedLockInHelper(std::mutex** slot)
      : bits_(~reinterpret_cast<std::uintptr_t>(slot)) {}

  void write() { helper(); }

  int FN_read_unlocked_bad() { return value_; }

 private:
  void helper() {
    std::lock_guard<std::mutex> guard(**reinterpret_cast<std::mutex**>(~bits_));
    value_ = 1;
  }

  std::uintptr_t bits_;
  int value_ = 0;
};
} // namespace mmio_absolute_address

// A store's address is not a variable: a global whose name matches how the
// address prints stays a location of its own, so the unlocked reads below
// still race with the locked writes.
extern void* null;
extern "C" {
void mmio_code_address();
extern void* _fun_mmio_code_address;
}

namespace mmio_absolute_address {

class NullNameCollision {
 public:
  void set() {
    std::lock_guard<std::mutex> guard(mutex_);
    *static_cast<volatile int*>(nullptr) = 0;
    ptr_ = null;
  }

  void* get_unlocked_bad() { return ptr_; }

 private:
  std::mutex mutex_;
  void* ptr_ = nullptr;
};

class FunctionNameCollision {
 public:
  void set() {
    std::lock_guard<std::mutex> guard(mutex_);
    *reinterpret_cast<int*>(mmio_code_address) = 0;
    ptr_ = _fun_mmio_code_address;
  }

  void* get_unlocked_bad() { return ptr_; }

 private:
  std::mutex mutex_;
  void* ptr_ = nullptr;
};
} // namespace mmio_absolute_address

namespace mmio_absolute_address {

// Taking the address of slots_.first to compute that of slots_.second reads
// neither field, so this unlocked store does not race with the locked write.
class AddressOnlyOperand {
 public:
  void write_first_locked(int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    slots_.first = v;
  }

  void write_second_unlocked_ok(int v) {
    *reinterpret_cast<int*>(
        ~(~reinterpret_cast<std::uintptr_t>(&slots_.first) - sizeof(int))) = v;
  }

 private:
  std::mutex mutex_;
  Slots slots_{};
};

// Computing an element's address reads its index, and that read races with the
// locked write.
class IndexOperand {
 public:
  void set_index_locked(unsigned v) {
    std::lock_guard<std::mutex> guard(mutex_);
    index_ = v & 1u;
  }

  void store_complemented_unlocked_bad(int v) {
    *reinterpret_cast<int*>(
        ~reinterpret_cast<std::uintptr_t>(&values_[index_])) = v;
  }

 private:
  std::mutex mutex_;
  unsigned index_ = 0;
  int values_[2]{};
};

// The address complements the address of value_ twice, which names value_ only
// if no cast in between narrows it, so the store records no write to value_ and
// the race goes unreported.
class DoubleComplement {
 public:
  void set_locked(int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    *reinterpret_cast<int*>(~~reinterpret_cast<std::uintptr_t>(&value_)) = v;
  }

  int FN_read_unlocked_bad() { return value_; }

 private:
  std::mutex mutex_;
  int value_ = 0;
};

// The helpers overwrite a local initialised with a constant through a computed
// address, so what they return is not that constant, and each locked write in
// the caller races with an unlocked read. The local's address is taken, so all
// that is known about it is forgotten after the store.
class OverwrittenLocal {
 public:
  void write_double_complement_locked(int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    first_ = pick_double_complement(v);
  }

  int read_double_complement_unlocked_bad() { return first_; }

  void write_xor_locked(int v, std::uintptr_t all_ones) {
    std::lock_guard<std::mutex> guard(mutex_);
    second_ = pick_xor(v, all_ones);
  }

  int read_xor_unlocked_bad() { return second_; }

 private:
  static int pick_double_complement(int v) {
    int result = 0;
    *reinterpret_cast<int*>(~~reinterpret_cast<std::uintptr_t>(&result)) = v;
    return result;
  }

  // writes result when all_ones is ~0
  static int pick_xor(int v, std::uintptr_t all_ones) {
    int result = 0;
    *reinterpret_cast<int*>(
        ~(reinterpret_cast<std::uintptr_t>(&result) ^ all_ones)) = v;
    return result;
  }

  std::mutex mutex_;
  int first_ = 0;
  int second_ = 0;
};

// The narrowing cast drops the tag in the upper half, so the store writes the
// global cell, and what pick returns is not the constant it stored first: the
// locked write in the caller races with the unlocked read.
int cell;

class NarrowedAddress {
 public:
  void write_locked(std::uint64_t tagged, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    value_ = pick(tagged, v);
  }

  int read_unlocked_bad() { return value_; }

 private:
  static int pick(std::uint64_t tagged, int v) {
    cell = 0;
    *reinterpret_cast<int*>(std::uintptr_t(~std::uint32_t(~tagged))) = v;
    return cell;
  }

  std::mutex mutex_;
  int value_ = 0;
};

// The address of slots_.first comes from a call, which reads nothing here, so
// the unlocked store does not race with the locked write.
class CallOperand {
 public:
  void write_first_locked(int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    slots_.first = v;
  }

  void write_second_unlocked_ok(int v) {
    *reinterpret_cast<int*>(~(
        ~reinterpret_cast<std::uintptr_t>(first_address()) - sizeof(int))) = v;
  }

 private:
  int* first_address() {
    std::lock_guard<std::mutex> guard(mutex_);
    return &slots_.first;
  }

  std::mutex mutex_;
  Slots slots_{};
};

// pick may return the shared payload instead of a fresh one, so what it returns
// is not owned, whichever branch ran: the locked write through pointer_ races
// with the unlocked read.
struct Payload {
  int value;
};

Payload shared_payload;

class JoinedOwnership {
 public:
  void set_and_write_locked(bool overwrite, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    pointer_ = pick(overwrite);
    pointer_->value = v;
  }

  int read_unlocked_bad() { return pointer_->value; }

 private:
  static Payload* pick(bool overwrite) {
    Payload* p = new Payload();
    if (overwrite) {
      auto encoded = ~reinterpret_cast<std::uintptr_t>(&p);
      *reinterpret_cast<Payload**>(~encoded) = &shared_payload;
    }
    return p;
  }

  std::mutex mutex_;
  Payload* pointer_ = nullptr;
};

// The store writes unrelated, but held has its address taken too, so what is
// known about it is forgotten: the write is no longer seen to be under the
// lock, and the race goes unreported.
class OverForgotten {
 public:
  void write_locked(int v) {
    bool held = mutex_.try_lock();
    [[maybe_unused]] bool* unused = &held;
    int unrelated = 0;
    auto encoded = ~reinterpret_cast<std::uintptr_t>(&unrelated);
    *reinterpret_cast<int*>(~encoded) = v;
    if (held) {
      value_ = v;
      mutex_.unlock();
    }
  }

  int FN_read_unlocked_bad() { return value_; }

 private:
  std::mutex mutex_;
  int value_ = 0;
};
} // namespace mmio_absolute_address
