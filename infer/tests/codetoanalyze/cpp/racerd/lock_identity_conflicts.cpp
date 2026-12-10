/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>
#include <shared_mutex>
#include <vector>

// Accesses that each hold a lock race when no lock of one can exclude a lock
// of the other: two different mutexes that are members of the object, or two
// global mutexes. Anything that may alias does not, nor does a lock that may
// still be held without being known by name, eg after a call that is not
// known.

namespace lock_identity_conflicts {

void use(int);
void keep(std::unique_lock<std::mutex>& lock);
void lock_unknown(std::mutex& mutex);

class DifferentMembers {
  std::mutex read_mutex_;
  std::mutex write_mutex_;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(write_mutex_);
    value_ = v;
  }
  void read_bad() {
    std::lock_guard<std::mutex> lock(read_mutex_);
    use(value_);
  }
  void read_unlocked_bad() { use(value_); }
  void write_ok(int v) {
    std::lock_guard<std::mutex> lock(write_mutex_);
    value_ = v + 1;
  }
};

class SameMember {
  mutable std::mutex mutex_;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = v;
  }
  void read_ok() {
    mutex_.lock();
    use(value_);
    mutex_.unlock();
  }
  int read_const_ok() const {
    std::lock_guard<std::mutex> lock(mutex_);
    return value_;
  }
};

// the reads hold a lock taken by a private helper or a lock() method
class PrivateHelper {
  std::mutex read_mutex_;
  std::mutex write_mutex_;
  int value_ = 0;
  void read() { use(value_); }
  void lock_reader() { read_mutex_.lock(); }
  void unlock_reader() { read_mutex_.unlock(); }

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(write_mutex_);
    value_ = v;
  }
  void read_via_helper_bad() {
    std::lock_guard<std::mutex> lock(read_mutex_);
    read();
  }
  void read_via_lock_method_bad() {
    lock_reader();
    use(value_);
    unlock_reader();
  }
};

// a protected helper is only called with a lock held, but not the writer's
class ProtectedHelper {
 public:
  void step_bad() {
    std::lock_guard<std::mutex> lock(step_mutex_);
    helper();
  }
  void chain_bad() {
    std::lock_guard<std::mutex> lock(step_mutex_);
    outer();
  }
  void write(int v) {
    std::lock_guard<std::mutex> lock(value_mutex_);
    value_ = v;
  }

 protected:
  void helper() { value_ += 1; }
  void outer() { inner(); }
  void inner() { value_ += 1; }

 private:
  std::mutex step_mutex_;
  std::mutex value_mutex_;
  int value_ = 0;
};

// the lock is named in the caller through the formal of a helper
class MutexArgument {
  std::mutex first_;
  std::mutex second_;
  int value_ = 0;
  void read_under(std::mutex* mutex) {
    mutex->lock();
    use(value_);
    mutex->unlock();
  }

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(first_);
    value_ = v;
  }
  void read_other_bad() { read_under(&second_); }
  void read_same_ok() { read_under(&first_); }
};

std::mutex global_read_mutex;
std::mutex global_write_mutex;

class GlobalMutexes {
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(global_write_mutex);
    value_ = v;
  }
  void read_bad() {
    std::lock_guard<std::mutex> lock(global_read_mutex);
    use(value_);
  }
  void read_ok() {
    std::lock_guard<std::mutex> lock(global_write_mutex);
    use(value_);
  }
};

struct Locks {
  std::mutex reader;
  std::mutex writer;
};

class NestedMembers {
  Locks locks_;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(locks_.writer);
    value_ = v;
  }
  void read_bad() {
    std::lock_guard<std::mutex> lock(locks_.reader);
    use(value_);
  }
};

// a write under a read lock races with a read under it
// Known FN: shared holds are not told apart from exclusive ones.
class WriteUnderSharedLock {
  std::shared_mutex mutex_;
  int value_ = 0;

 public:
  void write_shared(int v) {
    std::shared_lock<std::shared_mutex> lock(mutex_);
    value_ = v;
  }
  int FN_read_shared_bad() {
    std::shared_lock<std::shared_mutex> lock(mutex_);
    return value_;
  }
  int FN_read_lock_shared_bad() {
    mutex_.lock_shared();
    int value = value_;
    mutex_.unlock_shared();
    return value;
  }
};

class SharedReadExclusiveWrite {
  std::shared_mutex mutex_;
  int value_ = 0;

 public:
  void write(int v) {
    std::unique_lock<std::shared_mutex> lock(mutex_);
    value_ = v;
  }
  int read_shared_ok() {
    std::shared_lock<std::shared_mutex> lock(mutex_);
    return value_;
  }
};

// a call that is not known may take common_
class UnknownCallee {
  std::mutex common_, other_;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    value_ = v;
  }
  int read_ok() {
    std::lock_guard<std::mutex> lock(other_);
    lock_unknown(common_);
    return value_;
  }
};

class BothLocks {
  std::mutex first_;
  std::mutex second_;
  int value_ = 0;

 public:
  void write_second(int v) {
    std::lock_guard<std::mutex> lock(second_);
    value_ = v;
  }
  int read_both_ok() {
    std::scoped_lock lock(first_, second_);
    return value_;
  }
};

class BothLocksOther {
  std::mutex first_;
  std::mutex second_;
  std::mutex other_;
  int value_ = 0;

 public:
  void write_other(int v) {
    std::lock_guard<std::mutex> lock(other_);
    value_ = v;
  }
  int read_both_bad() {
    std::scoped_lock lock(first_, second_);
    return value_;
  }
};

class Recursive {
  std::recursive_mutex mutex_;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::recursive_mutex> lock(mutex_);
    value_ = v;
  }
  int read_ok() {
    mutex_.lock();
    mutex_.lock();
    mutex_.unlock();
    int value = value_;
    mutex_.unlock();
    return value;
  }
};

// the writer's mutex taken through an alias that cannot be told apart from it
class Aliases {
  std::mutex mutex_;
  std::mutex& alias_ = mutex_;
  std::mutex* pointer_ = &mutex_;
  int value_ = 0;
  std::mutex& get_mutex() { return *pointer_; }

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = v;
  }
  int read_reference_ok() {
    std::lock_guard<std::mutex> lock(alias_);
    return value_;
  }
  int read_pointer_ok() {
    std::lock_guard<std::mutex> lock(*pointer_);
    return value_;
  }
  int read_getter_ok() {
    std::lock_guard<std::mutex> lock(get_mutex());
    return value_;
  }
  int read_try_lock_ok() {
    int value = 0;
    if (mutex_.try_lock()) {
      value = value_;
      mutex_.unlock();
    }
    return value;
  }
};

class PointerMembers {
  std::mutex* first_;
  std::mutex* second_;
  int value_ = 0;

 public:
  PointerMembers(std::mutex* first, std::mutex* second)
      : first_(first), second_(second) {}
  void write(int v) {
    std::lock_guard<std::mutex> lock(*first_);
    value_ = v;
  }
  // Known FN: the two pointers may well point to the same mutex.
  int FN_read_other_pointer_bad() {
    std::lock_guard<std::mutex> lock(*second_);
    return value_;
  }
};

// the global may be the very object the method runs on
class GlobalInstance {
 public:
  std::mutex mutex_;
  int value_ = 0;
  void write(int v);
  int read_ok();
};

GlobalInstance global_instance;

void GlobalInstance::write(int v) {
  std::lock_guard<std::mutex> lock(mutex_);
  value_ = v;
}

int GlobalInstance::read_ok() {
  std::lock_guard<std::mutex> lock(global_instance.mutex_);
  return value_;
}

class Base {
 protected:
  std::mutex base_mutex_;
};

class DerivedSameLock : public Base {
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(base_mutex_);
    value_ = v;
  }
  int read_ok() {
    base_mutex_.lock();
    int value = value_;
    base_mutex_.unlock();
    return value;
  }
};

class ReturnedGuard {
  std::mutex mutex_;
  int value_ = 0;
  std::unique_lock<std::mutex> locked() {
    return std::unique_lock<std::mutex>(mutex_);
  }

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = v;
  }
  int read_ok() {
    auto lock = locked();
    return value_;
  }
};

class GuardMember {
  std::mutex mutex_;
  std::unique_lock<std::mutex> guard_{mutex_, std::defer_lock};
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = v;
  }
  int read_ok() {
    guard_.lock();
    int value = value_;
    guard_.unlock();
    return value;
  }
};

#define REQUIRES(...) __attribute__((requires_capability(__VA_ARGS__)))

class __attribute__((capability("mutex"))) Mutex {};
void acquire(Mutex* mutex) __attribute__((acquire_capability(mutex)));
void release(Mutex* mutex) __attribute__((release_capability(mutex)));

class RequirementBase {
 protected:
  std::mutex first_;
  std::mutex second_;
};

// capabilities named by entry attributes, on members of a base class
class DerivedRequirements : public RequirementBase {
  int value_ = 0;

 public:
  void write() REQUIRES(first_) { value_++; }
  int read_other_bad() REQUIRES(second_) { return value_; }
  int read_same_ok() REQUIRES(first_) { return value_; }
  int read_locked_same_ok() {
    first_.lock();
    int value = value_;
    first_.unlock();
    return value;
  }
};

// members of a union share their storage
union MutexUnion {
  std::mutex first;
  std::mutex second;
  MutexUnion() {}
  ~MutexUnion() {}
};

class UnionMembers {
  MutexUnion mutexes_;
  int value_ = 0;

 public:
  void write(int v) {
    mutexes_.first.lock();
    value_ = v;
    mutexes_.first.unlock();
  }
  int read_ok() {
    mutexes_.second.lock();
    int value = value_;
    mutexes_.second.unlock();
    return value;
  }
};

// a lock and a lock inside it are not told apart
class __attribute__((capability("mutex"))) OuterMutex {
 public:
  Mutex inner;
};
void acquire_outer(OuterMutex* mutex) __attribute__((acquire_capability(mutex)));
void release_outer(OuterMutex* mutex) __attribute__((release_capability(mutex)));

class InnerMutex {
  OuterMutex outer_;
  int value_ = 0;

 public:
  void write(int v) {
    acquire_outer(&outer_);
    value_ = v;
    release_outer(&outer_);
  }
  int read_ok() {
    acquire(&outer_.inner);
    int value = value_;
    release(&outer_.inner);
    return value;
  }
};

class __attribute__((scoped_lockable)) ScopedGuard {
 public:
  explicit ScopedGuard(std::mutex* mutex) __attribute__((acquire_capability(mutex)));
  ~ScopedGuard() __attribute__((release_capability()));
};

class CustomGuard {
  std::mutex mutex_;
  std::mutex other_;
  int value_ = 0;

 public:
  void write(int v) {
    mutex_.lock();
    value_ = v;
    mutex_.unlock();
  }
  int read_ok() {
    ScopedGuard guard(&mutex_);
    return value_;
  }
  int read_other_bad() {
    ScopedGuard guard(&other_);
    return value_;
  }
};

// the writer's mutex is also held by the reader, through a guard that does not
// name it
class AnonymousLock {
  std::mutex mutex_;
  std::mutex other_;
  std::unique_lock<std::mutex> guard_{mutex_, std::defer_lock};
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(mutex_);
    value_ = v;
  }
  int read_ok() {
    std::lock_guard<std::mutex> lock(other_);
    // the guard is a member: which lock it takes is not known here
    guard_.lock();
    int value = value_;
    guard_.unlock();
    return value;
  }
};

// a lock released by a pointer that points elsewhere since it was taken stays
// held: the read holds common_
class ReassignedPointer {
  std::mutex common_, other_, temporary_, readers_;
  std::mutex* pointer_ = &common_;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    value_ = v;
  }
  int read_ok() {
    std::lock_guard<std::mutex> lock(readers_);
    pointer_->lock();
    other_.lock();
    temporary_.lock();
    pointer_ = &temporary_;
    pointer_->unlock();
    int value = value_;
    common_.unlock();
    other_.unlock();
    pointer_ = &common_;
    return value;
  }
};

// the helper locks common_ and not the mutex passed to it
class ReassignedFormal {
  std::mutex common_, other_;
  int value_ = 0;
  void take(std::mutex* mutex) {
    mutex = &common_;
    mutex->lock();
  }

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    value_ = v;
  }
  int read_ok() {
    take(&other_);
    int value = value_;
    common_.unlock();
    return value;
  }
};

// the same, with the formal reassigned in a helper that passes it on
class ReassignedForwardedFormal {
  std::mutex common_, other_;
  int value_ = 0;
  void read_under(std::mutex* mutex) {
    mutex->lock();
    use(value_);
    mutex->unlock();
  }
  void forward(std::mutex* mutex) {
    mutex = &common_;
    read_under(mutex);
  }

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    value_ = v;
  }
  void read_ok() { forward(&other_); }
};

// common_ stays held when the try-lock fails, which the count of held locks
// does not show
class FailedTryLock {
  std::mutex common_, other_, attempted_;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    value_ = v;
  }
  int read_ok() {
    common_.lock();
    int value = 0;
    if (attempted_.try_lock()) {
      attempted_.unlock();
    } else {
      std::lock_guard<std::mutex> lock(other_);
      value = value_;
    }
    common_.unlock();
    return value;
  }
};

// common_ is still held once, beyond the count of held locks
class CountSaturation {
  std::mutex other_;
  std::recursive_mutex common_;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::recursive_mutex> lock(common_);
    value_ = v;
  }
  int read_ok() {
    common_.lock();
    common_.lock();
    common_.lock();
    common_.lock();
    common_.lock();
    common_.lock();
    common_.unlock();
    common_.unlock();
    common_.unlock();
    common_.unlock();
    common_.unlock();
    std::lock_guard<std::mutex> lock(other_);
    int value = value_;
    common_.unlock();
    return value;
  }
};

// a guard that holds nothing gives back nothing: common_ stays held
class EmptyGuard {
  std::mutex common_, other_;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    value_ = v;
  }
  int read_ok() {
    std::lock_guard<std::mutex> hold_common(common_);
    { std::unique_lock<std::mutex> deferred(common_, std::defer_lock); }
    std::lock_guard<std::mutex> hold_other(other_);
    return value_;
  }
};

// other_ may still be held after the helper, which is not known to release
// it, but that does not hide common_, held after the try-lock
class TryLockAfterHelperRelease {
  std::mutex common_, other_;
  int value_ = 0;
  void unlock_other() { other_.unlock(); }

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    value_ = v;
  }
  int read_ok() {
    other_.lock();
    unlock_other();
    int value = 0;
    if (common_.try_lock()) {
      value = value_;
      common_.unlock();
    }
    return value;
  }
};

// the call may move the lock out of the guard, so common_ may stay held
class EscapedGuard {
  std::mutex common_, other_;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    value_ = v;
  }
  int read_ok() {
    {
      std::unique_lock<std::mutex> lock(common_);
      keep(lock);
    }
    std::lock_guard<std::mutex> lock(other_);
    return value_;
  }
};

// a guard gives back the lock it took, so only the second one is held
class SequentialGuards {
  std::mutex common_, first_, second_;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    value_ = v;
  }
  int read_bad() {
    { std::lock_guard<std::mutex> lock(first_); }
    std::lock_guard<std::mutex> lock(second_);
    return value_;
  }
};

// a moved guard still holds common_
class MovedGuard {
  std::mutex common_;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    value_ = v;
  }
  int read_ok() {
    std::unique_lock<std::mutex> first(common_);
    std::unique_lock<std::mutex> second(std::move(first));
    return value_;
  }
};

// two wrappers of one mutex are two objects but one lock
class DistinctWrappers {
  std::mutex common_;
  std::unique_lock<std::mutex> left_{common_, std::defer_lock};
  std::unique_lock<std::mutex> right_{common_, std::defer_lock};
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::unique_lock<std::mutex>> lock(left_);
    value_ = v;
  }
  int read_ok() {
    std::lock_guard<std::unique_lock<std::mutex>> lock(right_);
    return value_;
  }
};

class ManyLocks {
  std::mutex common_, second_, third_, fourth_;
  std::recursive_mutex first_; // held twice, then one more lock than told apart
  int value_ = 0;
 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    value_ = v;
  }
  int read_ok() {
    std::lock_guard<std::recursive_mutex> outer(first_);
    std::scoped_lock lock(first_, second_, third_, fourth_, common_);
    return value_;
  }
};

// the inherited requirement names the base's common_, the writer's
class CapabilityBase {
 protected:
  std::mutex common_;

 public:
  virtual int read_ok() REQUIRES(common_) = 0;
  virtual int FN_read_own_requirement_bad() = 0;
};

class ShadowedCapability : public CapabilityBase {
  std::mutex common_;
  std::mutex other_;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(CapabilityBase::common_);
    value_ = v;
  }
  int read_ok() override { return value_; }
  // Known FN: the requirement of an override is not told apart from one it
  // inherits, whose names are those of another class.
  int FN_read_own_requirement_bad() override REQUIRES(other_) { return value_; }
};

// the two names are one mutex
extern "C" {
std::mutex lock_identity_global_common;
extern std::mutex lock_identity_global_alias
    __attribute__((alias("lock_identity_global_common")));
}

class SymbolAlias {
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(lock_identity_global_common);
    value_ = v;
  }
  int read_ok() {
    std::lock_guard<std::mutex> lock(lock_identity_global_alias);
    return value_;
  }
};

// an unprotected read and a read under another mutex at one call site: the
// existing report keeps its text
class MixedCallSite {
  std::mutex common_, other_;
  int legacy_ = 0;
  int new_race_ = 0;

  int read_both() {
    int result = legacy_;
    std::lock_guard<std::mutex> lock(other_);
    return result + new_race_;
  }

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    legacy_ = v;
    new_race_ = v;
  }
  int read_bad() { return read_both(); }
};

// the call through a pointer may take common_
class IndirectCallee {
  std::mutex common_, other_;
  void (*lock_)(std::mutex&) = nullptr;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    value_ = v;
  }
  int read_ok() {
    std::lock_guard<std::mutex> lock(other_);
    lock_(common_);
    return value_;
  }
};

// std::try_lock is not modelled: common_ is held when it returns -1
class MultiTryLock {
  std::mutex common_, other_, spare_;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    value_ = v;
  }
  int read_ok() {
    std::lock_guard<std::mutex> lock(other_);
    if (std::try_lock(common_, spare_) != -1) {
      return 0;
    }
    int value = value_;
    common_.unlock();
    spare_.unlock();
    return value;
  }
};

// a guard constructed with std::try_to_lock owns common_ when it converts to
// true
class TryToLockGuard {
  std::mutex common_, other_;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    value_ = v;
  }
  int read_ok() {
    std::lock_guard<std::mutex> hold_other(other_);
    std::unique_lock<std::mutex> hold_common(common_, std::try_to_lock);
    if (!hold_common) {
      return 0;
    }
    return value_;
  }
};

std::mutex callback_common;
std::mutex callback_other;

struct LockingElement {
  LockingElement() { callback_common.lock(); }
};

// the element constructor that resizing runs takes callback_common
class ContainerCallback {
  std::vector<LockingElement> elements_;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(callback_common);
    value_ = v;
  }
  int read_ok() {
    std::lock_guard<std::mutex> lock(callback_other);
    elements_.resize(1);
    int value = value_;
    callback_common.unlock();
    return value;
  }
};

struct VirtualRoot {
  virtual void take(std::mutex& left, std::mutex& right) { left.lock(); }
};

// the call runs the override, which takes right_
class VirtualDispatch final : public VirtualRoot {
  std::mutex left_, right_;
  int value_ = 0;

  void take(std::mutex& left, std::mutex& right) override { right.lock(); }

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(right_);
    value_ = v;
  }
  int read_ok() {
    static_cast<VirtualRoot*>(this)->take(left_, right_);
    int value = value_;
    right_.unlock();
    return value;
  }
};

// the declaration's other_ is the formal, which the definition calls held
class RenamedRequirement {
  std::mutex common_, other_;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    value_ = v;
  }
  int read_ok(std::mutex& other_) REQUIRES(other_);
};

int RenamedRequirement::read_ok(std::mutex& held) {
  if (&held != &common_) {
    return 0;
  }
  return value_;
}

// the guards swap their locks, so the one unlocked is spare_
class SwappedGuards {
  std::mutex common_, other_, spare_;
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    value_ = v;
  }
  int read_ok() {
    std::unique_lock<std::mutex> common(common_), spare(spare_);
    common.swap(spare);
    common.unlock();
    std::lock_guard<std::mutex> extra(other_);
    return value_;
  }
};

// the required capability is not known by name: it is the writer's mutex
class AnonymousRequirement {
  std::mutex common_, other_;
  int value_ = 0;
  std::mutex& get_common() { return common_; }

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    value_ = v;
  }
  int read_ok() REQUIRES(get_common()) {
    std::lock_guard<std::mutex> lock(other_);
    return value_;
  }
};

class UncheckedTimeout {
  std::timed_mutex common_;
  std::mutex other_;
  const std::chrono::seconds timeout_{1};
  int value_ = 0;

 public:
  void write(int v) {
    std::lock_guard<std::timed_mutex> lock(common_);
    value_ = v;
  }
  // Known FN: the read races when the timed try fails, but a guard that may
  // have taken its lock is taken to hold it.
  int FN_read_unchecked_bad() {
    std::lock_guard<std::mutex> hold_other(other_);
    std::unique_lock<std::timed_mutex> hold_common(common_, timeout_);
    return value_;
  }
};

class ObservedGuard {
  std::mutex common_, other_;
  int value_ = 0;
  void observe(std::unique_lock<std::mutex>& lock) {}

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    value_ = v;
  }
  // Known FN: a guard passed to a call is not followed, so its lock is taken to
  // stay held after the guard is destroyed.
  int FN_read_after_observed_bad() {
    {
      std::unique_lock<std::mutex> lock(common_);
      observe(lock);
    }
    std::lock_guard<std::mutex> lock(other_);
    return value_;
  }
};

// the helper detaches the guard from common_, which stays held after the guard
// is destroyed
class DetachedGuard {
  std::mutex common_, other_;
  int value_ = 0;
  void detach(std::unique_lock<std::mutex>& lock) { lock.release(); }

 public:
  void write(int v) {
    std::lock_guard<std::mutex> lock(common_);
    value_ = v;
  }
  int read_ok() {
    {
      std::unique_lock<std::mutex> lock(common_);
      detach(lock);
    }
    std::lock_guard<std::mutex> lock(other_);
    int value = value_;
    common_.unlock();
    return value;
  }
};

} // namespace lock_identity_conflicts
