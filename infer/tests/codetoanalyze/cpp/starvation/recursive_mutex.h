/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

#include <pthread.h>
#include "unpaired_mutex.h"

namespace pthread {

// the constructor is in recursive_mutex.cpp
class RecursiveMutex {
 public:
  RecursiveMutex();
  void lock() { pthread_mutex_lock(&mutex_); }
  void unlock() { pthread_mutex_unlock(&mutex_); }

 private:
  pthread_mutex_t mutex_;
};

// the constructor delegates the initialisation to a helper that reaches the
// mutex through [this] rather than being handed a pointer to it
class DelegatingRecursiveMutex {
 public:
  DelegatingRecursiveMutex();
  void lock() { pthread_mutex_lock(&mutex_); }
  void unlock() { pthread_mutex_unlock(&mutex_); }

 private:
  void initRecursive();
  pthread_mutex_t mutex_;
};

// the same, but not recursive: the control for DelegatingRecursiveMutex
class DelegatingMutex {
 public:
  DelegatingMutex();
  void lock() { pthread_mutex_lock(&mutex_); }
  void unlock() { pthread_mutex_unlock(&mutex_); }

 private:
  void initDefault();
  pthread_mutex_t mutex_;
};

// owns the mutex but locks it through a pointer to it
class PointerRecursiveMutex {
 public:
  PointerRecursiveMutex();
  void lock() { pthread_mutex_lock(mutex_); }
  void unlock() { pthread_mutex_unlock(mutex_); }

 private:
  pthread_mutex_t storage_;
  pthread_mutex_t* mutex_;
};

// the same, but not recursive: the control for PointerRecursiveMutex
class PointerMutex {
 public:
  PointerMutex();
  void lock() { pthread_mutex_lock(mutex_); }
  void unlock() { pthread_mutex_unlock(mutex_); }

 private:
  pthread_mutex_t storage_;
  pthread_mutex_t* mutex_;
};

// the recursive mutex is a field of a plain struct member, and the wrapper's
// constructor in recursive_mutex.cpp initialises it through that member
struct NestedRecursiveRaw {
  pthread_mutex_t mutex;
};

class NestedRecursiveMutex {
 public:
  NestedRecursiveMutex();
  void lock() { pthread_mutex_lock(&raw_.mutex); }
  void unlock() { pthread_mutex_unlock(&raw_.mutex); }

 private:
  NestedRecursiveRaw raw_;
};

// the same, but not recursive: the control for NestedRecursiveMutex
struct NestedRaw {
  pthread_mutex_t mutex;
};

class NestedMutex {
 public:
  NestedMutex();
  void lock() { pthread_mutex_lock(&raw_.mutex); }
  void unlock() { pthread_mutex_unlock(&raw_.mutex); }

 private:
  NestedRaw raw_;
};

// one struct type in two wrappers: the recursive one has its constructor in
// pthread.cpp, the other one (not recursive) in recursive_mutex.cpp
struct NestedSharedRaw {
  pthread_mutex_t mutex;
};

class NestedSharedRecursiveMutex {
 public:
  NestedSharedRecursiveMutex();
  void lock() { pthread_mutex_lock(&raw_.mutex); }
  void unlock() { pthread_mutex_unlock(&raw_.mutex); }

 private:
  NestedSharedRaw raw_;
};

class NestedSharedMutex {
 public:
  NestedSharedMutex();
  void lock() { pthread_mutex_lock(&raw_.mutex); }
  void unlock() { pthread_mutex_unlock(&raw_.mutex); }

 private:
  NestedSharedRaw raw_;
};

// two members of one struct type, and only the first one is made recursive by
// the constructor in recursive_mutex.cpp
struct NestedPairRaw {
  pthread_mutex_t mutex;
};

class NestedPairMutex {
 public:
  NestedPairMutex();
  void lock() { pthread_mutex_lock(&plain_.mutex); }
  void unlock() { pthread_mutex_unlock(&plain_.mutex); }

 private:
  NestedPairRaw recursive_;
  NestedPairRaw plain_;
};

// the outer wrapper's constructor in recursive_mutex.cpp makes the mutex of its
// own member recursive, and locks the inner wrapper, whose mutex of the same
// struct type is not recursive
struct NestedDeepRaw {
  pthread_mutex_t mutex;
};

class NestedInnerMutex {
 public:
  NestedInnerMutex();
  void lock() { pthread_mutex_lock(&raw_.mutex); }
  void unlock() { pthread_mutex_unlock(&raw_.mutex); }

 private:
  NestedDeepRaw raw_;
};

class NestedOuterMutex {
 public:
  NestedOuterMutex();
  void lock() { inner_.lock(); }
  void unlock() { inner_.unlock(); }

 private:
  NestedDeepRaw recursive_;
  NestedInnerMutex inner_;
};

// the constructors in recursive_mutex.cpp of the wrappers below make the mutex
// of a struct member recursive only in some of the ways these objects are
// built, or make another mutex recursive

// only the default constructor makes it recursive
struct NestedMixedRaw {
  pthread_mutex_t mutex;
};

class NestedMixedMutex {
 public:
  NestedMixedMutex();
  explicit NestedMixedMutex(int);
  void lock() { pthread_mutex_lock(&raw_.mutex); }
  void unlock() { pthread_mutex_unlock(&raw_.mutex); }

 private:
  NestedMixedRaw raw_;
};

// only when asked to
struct NestedConditionalRaw {
  pthread_mutex_t mutex;
};

class NestedConditionalMutex {
 public:
  explicit NestedConditionalMutex(bool recursive);
  void lock() { pthread_mutex_lock(&raw_.mutex); }
  void unlock() { pthread_mutex_unlock(&raw_.mutex); }

 private:
  NestedConditionalRaw raw_;
};

// the same, through the constructors a derived wrapper inherits
struct NestedInheritedRaw {
  pthread_mutex_t mutex;
};

class NestedInheritedBase {
 public:
  NestedInheritedBase();
  explicit NestedInheritedBase(int);

 protected:
  NestedInheritedRaw raw_;
};

class NestedInheritedMutex : public NestedInheritedBase {
 public:
  using NestedInheritedBase::NestedInheritedBase;
  void lock() { pthread_mutex_lock(&raw_.mutex); }
  void unlock() { pthread_mutex_unlock(&raw_.mutex); }
};

// the constructor makes the mutex of the OTHER wrapper recursive
struct NestedPeerRaw {
  pthread_mutex_t mutex;
};

class NestedPeerMutex {
 public:
  NestedPeerMutex(NestedPeerMutex& other, int);
  void lock() { pthread_mutex_lock(&raw_.mutex); }
  void unlock() { pthread_mutex_unlock(&raw_.mutex); }

 private:
  void makeRecursive();
  NestedPeerRaw raw_;
};

// the same helper, called on this object: recursive
struct NestedSelfRaw {
  pthread_mutex_t mutex;
};

class NestedSelfMutex {
 public:
  NestedSelfMutex();
  void lock() { pthread_mutex_lock(&raw_.mutex); }
  void unlock() { pthread_mutex_unlock(&raw_.mutex); }

 private:
  void makeRecursive();
  NestedSelfRaw raw_;
};

// locks through a pointer that is moved to another, plain mutex after the
// first one was made recursive
struct NestedRedirectedRaw {
  pthread_mutex_t mutex;
};

class NestedRedirectedMutex {
 public:
  NestedRedirectedMutex();
  void lock() { pthread_mutex_lock(&current_->mutex); }
  void unlock() { pthread_mutex_unlock(&current_->mutex); }

 private:
  NestedRedirectedRaw recursive_;
  NestedRedirectedRaw plain_;
  NestedRedirectedRaw* current_;
};

// makes a borrowed mutex recursive, which its owner may initialise again
struct NestedRefRaw {
  pthread_mutex_t mutex;
};

class NestedRefMutex {
 public:
  explicit NestedRefMutex(NestedRefRaw& raw);
  void lock() { pthread_mutex_lock(&ref_.mutex); }
  void unlock() { pthread_mutex_unlock(&ref_.mutex); }

 private:
  NestedRefRaw& ref_;
};

// made recursive by a helper, then destroyed and initialised again as plain
struct NestedReinitRaw {
  pthread_mutex_t mutex;
};

class NestedReinitMutex {
 public:
  NestedReinitMutex();
  void lock() { pthread_mutex_lock(&raw_.mutex); }
  void unlock() { pthread_mutex_unlock(&raw_.mutex); }

 private:
  NestedReinitRaw raw_;
};

// made recursive by a helper that is handed a pointer to the mutex
struct NestedHelperRaw {
  pthread_mutex_t mutex;
};

class NestedHelperMutex {
 public:
  NestedHelperMutex();
  void lock() { pthread_mutex_lock(&raw_.mutex); }
  void unlock() { pthread_mutex_unlock(&raw_.mutex); }

 private:
  NestedHelperRaw raw_;
};

// specialisations with the named kinds: PTHREAD_MUTEX_RECURSIVE for one,
// PTHREAD_MUTEX_NORMAL for the other
struct NestedTaggedRecursiveRaw {
  pthread_mutex_t mutex;
};

struct NestedTaggedNormalRaw {
  pthread_mutex_t mutex;
};

template <typename Raw>
class NestedTaggedMutex {
 public:
  NestedTaggedMutex();
  void lock() { pthread_mutex_lock(&raw_.mutex); }
  void unlock() { pthread_mutex_unlock(&raw_.mutex); }

 private:
  Raw raw_;
};

template <>
NestedTaggedMutex<NestedTaggedRecursiveRaw>::NestedTaggedMutex();
template <>
NestedTaggedMutex<NestedTaggedNormalRaw>::NestedTaggedMutex();

// the default constructor makes it recursive, the copy constructor the user
// wrote does not
struct NestedCopiedRaw {
  pthread_mutex_t mutex;
};

class NestedCopiedMutex {
 public:
  NestedCopiedMutex();
  NestedCopiedMutex(const NestedCopiedMutex& other);
  void lock() { pthread_mutex_lock(&raw_.mutex); }
  void unlock() { pthread_mutex_unlock(&raw_.mutex); }

 private:
  NestedCopiedRaw raw_;
};

// made recursive by a helper, and also constructed in pthread.cpp
struct NestedConstructedRaw {
  pthread_mutex_t mutex;
};

class NestedConstructedMutex {
 public:
  NestedConstructedMutex();
  void lock() { pthread_mutex_lock(&raw_.mutex); }
  void unlock() { pthread_mutex_unlock(&raw_.mutex); }

 private:
  NestedConstructedRaw raw_;
};

// global wrappers in pthread.cpp: the constructor makes the mutex recursive,
// and (the control) does not
struct NestedGlobalRaw {
  pthread_mutex_t mutex;
};

class NestedGlobalMutex {
 public:
  NestedGlobalMutex();
  void lock() { pthread_mutex_lock(&raw_.mutex); }
  void unlock() { pthread_mutex_unlock(&raw_.mutex); }

 private:
  NestedGlobalRaw raw_;
};

struct NestedGlobalPlainRaw {
  pthread_mutex_t mutex;
};

class NestedGlobalPlainMutex {
 public:
  NestedGlobalPlainMutex();
  void lock() { pthread_mutex_lock(&raw_.mutex); }
  void unlock() { pthread_mutex_unlock(&raw_.mutex); }

 private:
  NestedGlobalPlainRaw raw_;
};

} // namespace pthread
