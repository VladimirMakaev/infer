/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <pthread.h>
#include <mutex>
#include "recursive_mutex.h"

// mock of a header-only recursive mutex implemented with pthreads
namespace boost {
class recursive_mutex {
 public:
  recursive_mutex() {
    pthread_mutexattr_t attr;
    pthread_mutexattr_init(&attr);
    pthread_mutexattr_settype(&attr, PTHREAD_MUTEX_RECURSIVE);
    pthread_mutex_init(&m_, &attr);
    pthread_mutexattr_destroy(&attr);
  }
  void lock() { pthread_mutex_lock(&m_); }
  void unlock() { pthread_mutex_unlock(&m_); }

 private:
  pthread_mutex_t m_;
};
} // namespace boost

namespace pthread {

class Pthread {
 public:
  void lock_twice_bad() {
    pthread_mutex_lock(&mutex_);
    pthread_mutex_lock(&mutex_);
    x_++;
    pthread_mutex_unlock(&mutex_);
    pthread_mutex_unlock(&mutex_);
  }

  void increment() {
    pthread_mutex_lock(&mutex_);
    x_++;
    pthread_mutex_unlock(&mutex_);
  }

  void lock_sequentially_ok() {
    increment();
    increment();
  }

 private:
  pthread_mutex_t mutex_ = PTHREAD_MUTEX_INITIALIZER;
  int x_;
};

// Its own class, because a deadlock is grouped per canonical lock and a lock is named by the
// field it is: a second self deadlock on Pthread::mutex_ would be merged into lock_twice_bad's
// row and stop being asserted.
class PthreadCallUnderLock {
 public:
  void increment() {
    pthread_mutex_lock(&mutex_);
    x_++;
    pthread_mutex_unlock(&mutex_);
  }

  void call_under_lock_bad() {
    pthread_mutex_lock(&mutex_);
    increment();
    pthread_mutex_unlock(&mutex_);
  }

 private:
  pthread_mutex_t mutex_ = PTHREAD_MUTEX_INITIALIZER;
  int x_;
};

// a mutex class that is not modelled, implemented with pthreads
class InlineMutex {
 public:
  void lock() { pthread_mutex_lock(&mutex_); }
  void unlock() { pthread_mutex_unlock(&mutex_); }

 private:
  pthread_mutex_t mutex_ = PTHREAD_MUTEX_INITIALIZER;
};

class UseInlineMutex {
 public:
  void increment() {
    mutex_.lock();
    x_++;
    mutex_.unlock();
  }

  void call_under_lock_bad() {
    mutex_.lock();
    increment();
    mutex_.unlock();
  }

 private:
  InlineMutex mutex_;
  int x_;
};

class BoostRecursiveMutex {
 public:
  void increment() {
    mutex_.lock();
    x_++;
    mutex_.unlock();
  }

  void call_under_lock_ok() {
    mutex_.lock();
    increment();
    mutex_.unlock();
  }

  void lock_guard_twice_ok() {
    std::lock_guard<boost::recursive_mutex> l1(mutex_);
    std::lock_guard<boost::recursive_mutex> l2(mutex_);
  }

 private:
  boost::recursive_mutex mutex_;
  int x_;
};

class UseRecursiveMutex {
 public:
  void increment() {
    mutex_.lock();
    x_++;
    mutex_.unlock();
  }

  void call_under_lock_ok() {
    mutex_.lock();
    increment();
    mutex_.unlock();
  }

 private:
  RecursiveMutex mutex_;
  int x_;
};

// the mutex is recursive, but its constructor delegates the initialisation to a
// helper, and the wrapper is defined in another translation unit
class UseDelegatingRecursiveMutex {
 public:
  void increment() {
    mutex_.lock();
    x_++;
    mutex_.unlock();
  }

  void call_under_lock_ok() {
    mutex_.lock();
    increment();
    mutex_.unlock();
  }

 private:
  DelegatingRecursiveMutex mutex_;
  int x_;
};

// control: the same shape on a mutex that is not recursive
class UseDelegatingMutex {
 public:
  void increment() {
    mutex_.lock();
    x_++;
    mutex_.unlock();
  }

  void call_under_lock_bad() {
    mutex_.lock();
    increment();
    mutex_.unlock();
  }

 private:
  DelegatingMutex mutex_;
  int x_;
};

// the mutex is recursive and is locked through a pointer to it
class UsePointerRecursiveMutex {
 public:
  void increment() {
    mutex_.lock();
    x_++;
    mutex_.unlock();
  }

  void call_under_lock_ok() {
    mutex_.lock();
    increment();
    mutex_.unlock();
  }

 private:
  PointerRecursiveMutex mutex_;
  int x_;
};

// control: the same shape on a mutex that is not recursive
class UsePointerMutex {
 public:
  void increment() {
    mutex_.lock();
    x_++;
    mutex_.unlock();
  }

  void call_under_lock_bad() {
    mutex_.lock();
    increment();
    mutex_.unlock();
  }

 private:
  PointerMutex mutex_;
  int x_;
};

#ifdef PTHREAD_RECURSIVE_MUTEX_INITIALIZER_NP
#define RECURSIVE_MUTEX_INITIALIZER PTHREAD_RECURSIVE_MUTEX_INITIALIZER_NP
#else
#define RECURSIVE_MUTEX_INITIALIZER PTHREAD_RECURSIVE_MUTEX_INITIALIZER
#endif

class RecursiveInitializer {
 public:
  void lock_twice_ok() {
    pthread_mutex_lock(&mutex_);
    pthread_mutex_lock(&mutex_);
    pthread_mutex_unlock(&mutex_);
    pthread_mutex_unlock(&mutex_);
  }

 private:
  pthread_mutex_t mutex_ = RECURSIVE_MUTEX_INITIALIZER;
};

void use_recursive_initializer() {
  RecursiveInitializer r;
  r.lock_twice_ok();
}

// the in-class initializer is only seen in the implicit constructor, which is
// not emitted here
class NotConstructedRecursiveInitializer {
 public:
  void FP_lock_twice_ok() {
    pthread_mutex_lock(&mutex_);
    pthread_mutex_lock(&mutex_);
    pthread_mutex_unlock(&mutex_);
    pthread_mutex_unlock(&mutex_);
  }

 private:
  pthread_mutex_t mutex_ = RECURSIVE_MUTEX_INITIALIZER;
};

class RecursiveInitializerInConstructor {
 public:
  RecursiveInitializerInConstructor() : mutex_(RECURSIVE_MUTEX_INITIALIZER) {}

  void lock_twice_ok() {
    pthread_mutex_lock(&mutex_);
    pthread_mutex_lock(&mutex_);
    pthread_mutex_unlock(&mutex_);
    pthread_mutex_unlock(&mutex_);
  }

 private:
  pthread_mutex_t mutex_;
};

// the recursive mutex is a field of a struct member of the wrapper, and it is
// initialised through that member by the wrapper's constructor, in
// recursive_mutex.cpp, not by one of the struct: the constructors of the
// classes owning a field on the path to the mutex are searched
class UseNestedRecursiveMutex {
 public:
  void increment() {
    mutex_.lock();
    x_++;
    mutex_.unlock();
  }

  void call_under_lock_ok() {
    mutex_.lock();
    increment();
    mutex_.unlock();
  }

 private:
  NestedRecursiveMutex mutex_;
  int x_;
};

// control: the same shape on a mutex that is not recursive
class UseNestedMutex {
 public:
  void increment() {
    mutex_.lock();
    x_++;
    mutex_.unlock();
  }

  void call_under_lock_bad() {
    mutex_.lock();
    increment();
    mutex_.unlock();
  }

 private:
  NestedMutex mutex_;
  int x_;
};

// the constructor is in this file, so the initialisation is found
NestedSharedRecursiveMutex::NestedSharedRecursiveMutex() {
  pthread_mutexattr_t attr;
  pthread_mutexattr_init(&attr);
  pthread_mutexattr_settype(&attr, PTHREAD_MUTEX_RECURSIVE);
  pthread_mutex_init(&raw_.mutex, &attr);
  pthread_mutexattr_destroy(&attr);
}

class UseNestedSharedRecursiveMutex {
 public:
  void increment() {
    mutex_.lock();
    x_++;
    mutex_.unlock();
  }

  void call_under_lock_ok() {
    mutex_.lock();
    increment();
    mutex_.unlock();
  }

 private:
  NestedSharedRecursiveMutex mutex_;
  int x_;
};

// not recursive, but the initialisation above is of a field of the same struct
// type in this file, and that is all the search compares
class UseNestedSharedMutex {
 public:
  void increment() {
    mutex_.lock();
    x_++;
    mutex_.unlock();
  }

  void FN_call_under_lock_bad() {
    mutex_.lock();
    increment();
    mutex_.unlock();
  }

 private:
  NestedSharedMutex mutex_;
  int x_;
};

// control: the member locked here is not recursive, although the wrapper's
// constructor makes the same field of its other member, of the same struct
// type, recursive
class UseNestedPairMutex {
 public:
  void increment() {
    mutex_.lock();
    x_++;
    mutex_.unlock();
  }

  void call_under_lock_bad() {
    mutex_.lock();
    increment();
    mutex_.unlock();
  }

 private:
  NestedPairMutex mutex_;
  int x_;
};

// control: the mutex locked here is in the inner wrapper and is not recursive,
// although the outer wrapper's constructor makes the same field of its own
// member recursive
class UseNestedOuterMutex {
 public:
  void increment() {
    mutex_.lock();
    x_++;
    mutex_.unlock();
  }

  void call_under_lock_bad() {
    mutex_.lock();
    increment();
    mutex_.unlock();
  }

 private:
  NestedOuterMutex mutex_;
  int x_;
};

// controls: built by the constructor that does not make the mutex recursive
class UseNestedMixedMutex {
 public:
  UseNestedMixedMutex() : mutex_(0) {}

  void lock_twice_bad() {
    mutex_.lock();
    mutex_.lock();
    mutex_.unlock();
    mutex_.unlock();
  }

 private:
  NestedMixedMutex mutex_;
};

class UseNestedConditionalMutex {
 public:
  UseNestedConditionalMutex() : mutex_(false) {}

  void lock_twice_bad() {
    mutex_.lock();
    mutex_.lock();
    mutex_.unlock();
    mutex_.unlock();
  }

 private:
  NestedConditionalMutex mutex_;
};

class UseNestedInheritedMutex {
 public:
  UseNestedInheritedMutex() : mutex_(0) {}

  void lock_twice_bad() {
    mutex_.lock();
    mutex_.lock();
    mutex_.unlock();
    mutex_.unlock();
  }

 private:
  NestedInheritedMutex mutex_;
};

// control: each wrapper makes the other one's mutex recursive, and its own
// plain, and mutex_ is built last
class UseNestedPeerMutex {
 public:
  UseNestedPeerMutex() : first_(mutex_, 0), mutex_(first_, 0) {}

  void lock_twice_bad() {
    mutex_.lock();
    mutex_.lock();
    mutex_.unlock();
    mutex_.unlock();
  }

 private:
  NestedPeerMutex first_;
  NestedPeerMutex mutex_;
};

class UseNestedSelfMutex {
 public:
  void lock_twice_ok() {
    mutex_.lock();
    mutex_.lock();
    mutex_.unlock();
    mutex_.unlock();
  }

 private:
  NestedSelfMutex mutex_;
};

// control: the mutex locked is the plain one
class UseNestedRedirectedMutex {
 public:
  void lock_twice_bad() {
    mutex_.lock();
    mutex_.lock();
    mutex_.unlock();
    mutex_.unlock();
  }

 private:
  NestedRedirectedMutex mutex_;
};

// control: the borrowed mutex is initialised again, as plain
class UseNestedRefMutex {
 public:
  UseNestedRefMutex() : mutex_(raw_) {
    pthread_mutex_destroy(&raw_.mutex);
    pthread_mutex_init(&raw_.mutex, nullptr);
  }

  void lock_twice_bad() {
    mutex_.lock();
    mutex_.lock();
    mutex_.unlock();
    mutex_.unlock();
  }

 private:
  NestedRefRaw raw_;
  NestedRefMutex mutex_;
};

class UseNestedReinitMutex {
 public:
  void lock_twice_bad() {
    mutex_.lock();
    mutex_.lock();
    mutex_.unlock();
    mutex_.unlock();
  }

 private:
  NestedReinitMutex mutex_;
};

class UseNestedHelperMutex {
 public:
  void lock_twice_ok() {
    mutex_.lock();
    mutex_.lock();
    mutex_.unlock();
    mutex_.unlock();
  }

 private:
  NestedHelperMutex mutex_;
};

class UseNestedTaggedMutex {
 public:
  void lock_recursive_twice_ok() {
    recursive_.lock();
    recursive_.lock();
    recursive_.unlock();
    recursive_.unlock();
  }

  void lock_normal_twice_bad() {
    normal_.lock();
    normal_.lock();
    normal_.unlock();
    normal_.unlock();
  }

 private:
  NestedTaggedMutex<NestedTaggedRecursiveRaw> recursive_;
  NestedTaggedMutex<NestedTaggedNormalRaw> normal_;
};

// control: the mutex locked is a copy, which is plain
class UseNestedCopiedMutex {
 public:
  UseNestedCopiedMutex() : original_(), mutex_(original_) {}

  void lock_twice_bad() {
    mutex_.lock();
    mutex_.lock();
    mutex_.unlock();
    mutex_.unlock();
  }

 private:
  NestedCopiedMutex original_;
  NestedCopiedMutex mutex_;
};

// the wrapper is constructed in this file too, which declares its implicit copy
// and move constructors; recursive_mutex.cpp translates them as the compiler's
class UseNestedConstructedMutex {
 public:
  void lock_twice_ok() {
    mutex_.lock();
    mutex_.lock();
    mutex_.unlock();
    mutex_.unlock();
  }

 private:
  NestedConstructedMutex mutex_;
};

NestedConstructedMutex constructed_mutex;

// the same, but no source file is named after the wrapper's header, so its
// implicit constructors declared here cannot be told from ones a user wrote
class UseNestedUnpairedMutex {
 public:
  void FP_lock_twice_ok() {
    mutex_.lock();
    mutex_.lock();
    mutex_.unlock();
    mutex_.unlock();
  }

 private:
  NestedUnpairedMutex mutex_;
};

NestedUnpairedMutex unpaired_mutex;

// a global wrapper is exactly of its class, so its constructors are all that
// build it
NestedGlobalMutex global_mutex;

void lock_global_twice_ok() {
  global_mutex.lock();
  global_mutex.lock();
  global_mutex.unlock();
  global_mutex.unlock();
}

// control: the constructor of this one leaves the mutex plain
NestedGlobalPlainMutex global_plain_mutex;

void lock_global_plain_twice_bad() {
  global_plain_mutex.lock();
  global_plain_mutex.lock();
  global_plain_mutex.unlock();
  global_plain_mutex.unlock();
}

} // namespace pthread
