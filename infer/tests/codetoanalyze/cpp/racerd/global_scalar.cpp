/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Globals read or written whole, with no field or array step: a scalar, a
// pointer, an enum, a static member. Each class writes the global under its
// lock and touches it again elsewhere.
namespace std {
struct __attribute__((capability("mutex"))) mutex {
  mutex();
  void lock();
  void unlock();
};
template <class M>
struct lock_guard {
  explicit lock_guard(M&);
  ~lock_guard();
};
} // namespace std

namespace global_scalar {

int gCounter;
static int sFileCounter;
thread_local int tCounter;
int* gPointer;
const int kLimit = 8;
enum Mode { kOff, kOn };
Mode gMode;
bool gFlag;
int gArray[4];
struct Box {
  int value;
};
Box gBox;
int gCallee;
int gLockedBoth;
int gNoLockClass;
int gAddr;
int gIncrement;
int gElsewhere;
int gTarget;
int* gTargetPointer = &gTarget;
typedef _Atomic(int) AtomicInt;
AtomicInt gAtomic;
_Atomic(int) gAtomicCount;
int* gDerefPointer;
int gFirst;
int gSecond;
int* gChoice = &gFirst;
int gBuiltinOnly;
int gBuiltinMixed;
struct Cell {
  int value;
};
Cell* gSelected;
int gReturnedCounter;
int gAtomicThenPlainWrite;
int gPlainThenAtomicWrite;
int gAtomicThenPlainRead;
int gPlainThenAtomicRead;
int gThroughPointer;
int gThroughPointerMixed;
int gLoadedIntoItself;
int gExchanged;
int gExchangeInput;
int gExchangeOutput;
int gCompared;
int gExpected;
int gDesired;
int gRmwMixed;

void consume(int*);

class PlainScalar {
  std::mutex mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    gCounter = 1;
  }
  int read_bad() { return gCounter; }
};

class FileStaticScalar {
  std::mutex mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    sFileCounter = 1;
  }
  int read_bad() { return sFileCounter; }
};

// one copy per thread
class ThreadLocalScalar {
  std::mutex mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    tCounter = 1;
  }
  int read_ok() { return tCounter; }
};

// the race is on the pointer itself
class GlobalPointer {
  std::mutex mutex_;

 public:
  void reset(int* p) {
    std::lock_guard<std::mutex> l(mutex_);
    gPointer = p;
  }
  int* get_bad() { return gPointer; }
};

// never written
class ConstGlobal {
  std::mutex mutex_;
  int value_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    value_ = kLimit;
  }
  int limit_ok() { return kLimit; }
};

class GlobalEnum {
  std::mutex mutex_;

 public:
  void set_on() {
    std::lock_guard<std::mutex> l(mutex_);
    gMode = kOn;
  }
  bool is_on_bad() { return gMode == kOn; }
};

class GlobalFlag {
  std::mutex mutex_;

 public:
  void arm() {
    std::lock_guard<std::mutex> l(mutex_);
    gFlag = true;
  }
  int poll_bad() {
    if (gFlag) {
      return 1;
    }
    return 0;
  }
};

// an element of a global array, which was already reported
class GlobalArray {
  std::mutex mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    gArray[0] = 1;
  }
  int read_bad() { return gArray[0]; }
};

// a field of a global struct, which was already reported
class GlobalStructField {
  std::mutex mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    gBox.value = 1;
  }
  int read_bad() { return gBox.value; }
};

void bump_callee() { gCallee = 2; }

// the write happens in a free function called under the lock
class CalleeWrite {
  std::mutex mutex_;

 public:
  void bump() {
    std::lock_guard<std::mutex> l(mutex_);
    bump_callee();
  }
  int read_bad() { return gCallee; }
};

class BothLocked {
  std::mutex mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    gLockedBoth = 1;
  }
  int read_ok() {
    std::lock_guard<std::mutex> l(mutex_);
    return gLockedBoth;
  }
};

// no lock and no other sign of concurrency
class NoLock {
 public:
  void write() { gNoLockClass = 1; }
  int read_ok() { return gNoLockClass; }
};

class StaticMember {
  std::mutex mutex_;
  static int count_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    count_ = 1;
  }
  int read_bad() { return count_; }
};
int StaticMember::count_;

// A function-local static is shared, but static locals are not tracked.
class FunctionStatic {
  std::mutex mutex_;

 public:
  int FN_touch_static_local_bad(bool write) {
    static int value;
    if (write) {
      std::lock_guard<std::mutex> l(mutex_);
      value = 1;
      return 0;
    }
    return value;
  }
};

// the address is passed on, nothing is read
class AddressTaken {
  std::mutex mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    gAddr = 1;
  }
  void pass_ok() { consume(&gAddr); }
};

// the read of the increment races with the locked write
class Increment {
  std::mutex mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    gIncrement = 0;
  }
  void bump_bad() { gIncrement++; }
};

class WritesElsewhere {
  std::mutex mutex_;

 public:
  void set() {
    std::lock_guard<std::mutex> l(mutex_);
    gElsewhere = 1;
  }
};

// Accesses are paired within a class, and no method of this one writes the
// global, so the locked write in another class is not seen.
class ReadsElsewhere {
  std::mutex mutex_;
  int value_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    value_ = 1;
  }
  int FN_read_written_elsewhere_bad() { return gElsewhere; }
};

// A dereference step is not recorded for any base, so the pointee of a
// global pointer is not seen.
class Pointee {
  std::mutex mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    *gTargetPointer = 1;
  }
  int FN_read_pointee_bad() { return *gTargetPointer; }
};

// Reading through the pointer also reads the pointer, but only a global read
// or written whole is recorded.
class PointerReadByDereference {
  std::mutex mutex_;

 public:
  void reset(int* p) {
    std::lock_guard<std::mutex> l(mutex_);
    gDerefPointer = p;
  }
  int FN_read_pointer_bad() { return *gDerefPointer; }
};

// loads and stores of an _Atomic global are atomic
class AtomicGlobal {
  std::mutex mutex_;

 public:
  void write_ok(int n) {
    std::lock_guard<std::mutex> l(mutex_);
    gAtomic = n;
  }
  int read_ok() { return gAtomic; }
};

class AtomicIncrement {
  std::mutex mutex_;

 public:
  void reset_ok() {
    std::lock_guard<std::mutex> l(mutex_);
    gAtomicCount = 0;
  }
  void bump_ok() { gAtomicCount++; }
};

// The pointer is read under the lock in the helper; the caller only compares
// the value it returns.
class LockedReturn {
  std::mutex mutex_;

 public:
  void set() {
    std::lock_guard<std::mutex> l(mutex_);
    gChoice = &gSecond;
  }
  bool test_ok() { return get_locked() != nullptr; }

 private:
  int* get_locked() {
    std::lock_guard<std::mutex> l(mutex_);
    return gChoice;
  }
};

// atomic builtins on a plain global: two atomic accesses do not race
class AtomicBuiltins {
  std::mutex mutex_;

 public:
  void store() {
    std::lock_guard<std::mutex> l(mutex_);
    __atomic_store_n(&gBuiltinOnly, 1, __ATOMIC_SEQ_CST);
  }
  int load_ok() { return __atomic_load_n(&gBuiltinOnly, __ATOMIC_SEQ_CST); }
  void add_ok() { __atomic_fetch_add(&gBuiltinOnly, 1, __ATOMIC_SEQ_CST); }
};

// an atomic store does not make a plain read of the same global safe
class AtomicBuiltinMixed {
  std::mutex mutex_;

 public:
  void store() {
    std::lock_guard<std::mutex> l(mutex_);
    __atomic_store_n(&gBuiltinMixed, 1, __ATOMIC_SEQ_CST);
  }
  int plain_read_bad() { return gBuiltinMixed; }
};

// The helper reads the pointer under its own lock; the caller reads a field
// through the returned pointer without the writer's lock, and also compares
// the returned value, which reads nothing more.
class ReturnedPointer {
  std::mutex cell_mutex_;
  std::mutex selection_mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(cell_mutex_);
    gSelected->value = 1;
  }
  int read_field_bad() { return get()->value; }
  bool compare_ok() { return get() != nullptr; }

 private:
  Cell* get() {
    std::lock_guard<std::mutex> l(selection_mutex_);
    return gSelected;
  }
};

// the caller reads the global through the returned address, after the lock
class ReturnedAddress {
  std::mutex mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    gReturnedCounter = 1;
  }
  int read_after_return_bad() { return *get(); }

 private:
  int* get() {
    std::lock_guard<std::mutex> l(mutex_);
    if (gReturnedCounter == 0) {
      return nullptr;
    }
    return &gReturnedCounter;
  }
};

// a plain store races with an atomic load, in either order with the atomic one
class AtomicThenPlainWrite {
  std::mutex mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    __atomic_store_n(&gAtomicThenPlainWrite, 1, __ATOMIC_SEQ_CST);
    gAtomicThenPlainWrite = 2;
  }
  int read_bad() { return __atomic_load_n(&gAtomicThenPlainWrite, __ATOMIC_SEQ_CST); }
};

class PlainThenAtomicWrite {
  std::mutex mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    gPlainThenAtomicWrite = 2;
    __atomic_store_n(&gPlainThenAtomicWrite, 1, __ATOMIC_SEQ_CST);
  }
  int read_bad() { return __atomic_load_n(&gPlainThenAtomicWrite, __ATOMIC_SEQ_CST); }
};

// a plain read races with an atomic store, in either order with an atomic read
class AtomicThenPlainRead {
  std::mutex mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    __atomic_store_n(&gAtomicThenPlainRead, 1, __ATOMIC_SEQ_CST);
  }
  int read_bad() {
    int atomic = __atomic_load_n(&gAtomicThenPlainRead, __ATOMIC_SEQ_CST);
    return atomic + gAtomicThenPlainRead;
  }
};

class PlainThenAtomicRead {
  std::mutex mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    __atomic_store_n(&gPlainThenAtomicRead, 1, __ATOMIC_SEQ_CST);
  }
  int read_bad() {
    int plain = gPlainThenAtomicRead;
    return plain + __atomic_load_n(&gPlainThenAtomicRead, __ATOMIC_SEQ_CST);
  }
};

static int* through_pointer() { return &gThroughPointer; }

// atomic builtins whose target is a pointer value
class AtomicThroughPointer {
  std::mutex mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    __atomic_store_n(&gThroughPointer, 1, __ATOMIC_SEQ_CST);
  }
  int load_ok() { return __atomic_load_n(through_pointer(), __ATOMIC_SEQ_CST); }
  int add_ok() { return __atomic_fetch_add(through_pointer(), 1, __ATOMIC_SEQ_CST); }
  int exchange_ok() { return __atomic_exchange_n(through_pointer(), 3, __ATOMIC_SEQ_CST); }
};

static int* through_pointer_mixed() { return &gThroughPointerMixed; }

// Which global an atomic builtin reaches through a pointer value is not known
// where the access is recorded, so such a procedure records no access to a
// whole global.
class AtomicThroughPointerMixed {
  std::mutex mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    gThroughPointerMixed = 1;
  }
  int FN_load_bad() { return __atomic_load_n(through_pointer_mixed(), __ATOMIC_SEQ_CST); }
};

// the load is atomic, the store to the same global as output operand is not
class AtomicLoadIntoItself {
  std::mutex mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    __atomic_load(&gLoadedIntoItself, &gLoadedIntoItself, __ATOMIC_SEQ_CST);
  }
  int read_bad() { return __atomic_load_n(&gLoadedIntoItself, __ATOMIC_SEQ_CST); }
};

// input, output, expected and desired operands are accessed plainly
class AtomicPlainOperands {
  std::mutex mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    __atomic_exchange(&gExchanged, &gExchangeInput, &gExchangeOutput, __ATOMIC_SEQ_CST);
    __atomic_compare_exchange(&gCompared, &gExpected, &gDesired, false, __ATOMIC_SEQ_CST,
                              __ATOMIC_SEQ_CST);
  }
  int read_output_bad() { return __atomic_load_n(&gExchangeOutput, __ATOMIC_SEQ_CST); }
  int read_expected_bad() { return __atomic_load_n(&gExpected, __ATOMIC_SEQ_CST); }
  int exchanged_ok() { return __atomic_load_n(&gExchanged, __ATOMIC_SEQ_CST); }
};

// an unlocked atomic read-modify-write races with a locked plain store
class AtomicRmwMixed {
  std::mutex mutex_;

 public:
  void write() {
    std::lock_guard<std::mutex> l(mutex_);
    gRmwMixed = 1;
  }
  int add_bad() { return __atomic_fetch_add(&gRmwMixed, 1, __ATOMIC_SEQ_CST); }
};

// A plain read of an _Atomic global through a cast races with its atomic
// store, but every access to an _Atomic global is taken as atomic.
class PunnedAtomicRead {
  std::mutex mutex_;

 public:
  void write(int n) {
    std::lock_guard<std::mutex> l(mutex_);
    gAtomic = n;
  }
  int FN_punned_read_bad() { return *reinterpret_cast<int*>(&gAtomic); }
};

} // namespace global_scalar
