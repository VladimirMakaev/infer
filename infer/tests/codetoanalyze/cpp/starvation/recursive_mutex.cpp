/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "recursive_mutex.h"

namespace pthread {

RecursiveMutex::RecursiveMutex() {
  pthread_mutexattr_t attr;
  pthread_mutexattr_init(&attr);
  pthread_mutexattr_settype(&attr, PTHREAD_MUTEX_RECURSIVE);
  pthread_mutex_init(&mutex_, &attr);
  pthread_mutexattr_destroy(&attr);
}

void DelegatingRecursiveMutex::initRecursive() {
  pthread_mutexattr_t attr;
  pthread_mutexattr_init(&attr);
  pthread_mutexattr_settype(&attr, PTHREAD_MUTEX_RECURSIVE);
  pthread_mutex_init(&mutex_, &attr);
  pthread_mutexattr_destroy(&attr);
}

DelegatingRecursiveMutex::DelegatingRecursiveMutex() { initRecursive(); }

void DelegatingMutex::initDefault() { pthread_mutex_init(&mutex_, nullptr); }

DelegatingMutex::DelegatingMutex() { initDefault(); }

PointerRecursiveMutex::PointerRecursiveMutex() {
  pthread_mutexattr_t attr;
  pthread_mutexattr_init(&attr);
  pthread_mutexattr_settype(&attr, PTHREAD_MUTEX_RECURSIVE);
  pthread_mutex_init(&storage_, &attr);
  pthread_mutexattr_destroy(&attr);
  mutex_ = &storage_;
}

PointerMutex::PointerMutex() {
  pthread_mutex_init(&storage_, nullptr);
  mutex_ = &storage_;
}

NestedRecursiveMutex::NestedRecursiveMutex() {
  pthread_mutexattr_t attr;
  pthread_mutexattr_init(&attr);
  pthread_mutexattr_settype(&attr, PTHREAD_MUTEX_RECURSIVE);
  pthread_mutex_init(&raw_.mutex, &attr);
  pthread_mutexattr_destroy(&attr);
}

NestedMutex::NestedMutex() { pthread_mutex_init(&raw_.mutex, nullptr); }

NestedSharedMutex::NestedSharedMutex() {
  pthread_mutex_init(&raw_.mutex, nullptr);
}

NestedPairMutex::NestedPairMutex() {
  pthread_mutexattr_t attr;
  pthread_mutexattr_init(&attr);
  pthread_mutexattr_settype(&attr, PTHREAD_MUTEX_RECURSIVE);
  pthread_mutex_init(&recursive_.mutex, &attr);
  pthread_mutexattr_destroy(&attr);
  pthread_mutex_init(&plain_.mutex, nullptr);
}

NestedInnerMutex::NestedInnerMutex() {
  pthread_mutex_init(&raw_.mutex, nullptr);
}

NestedOuterMutex::NestedOuterMutex() {
  pthread_mutexattr_t attr;
  pthread_mutexattr_init(&attr);
  pthread_mutexattr_settype(&attr, PTHREAD_MUTEX_RECURSIVE);
  pthread_mutex_init(&recursive_.mutex, &attr);
  pthread_mutexattr_destroy(&attr);
}

static void makeRecursive(pthread_mutex_t* mutex) {
  pthread_mutexattr_t attr;
  pthread_mutexattr_init(&attr);
  pthread_mutexattr_settype(&attr, PTHREAD_MUTEX_RECURSIVE);
  pthread_mutex_init(mutex, &attr);
  pthread_mutexattr_destroy(&attr);
}

static void makeNormal(pthread_mutex_t* mutex) {
  pthread_mutexattr_t attr;
  pthread_mutexattr_init(&attr);
  pthread_mutexattr_settype(&attr, PTHREAD_MUTEX_NORMAL);
  pthread_mutex_init(mutex, &attr);
  pthread_mutexattr_destroy(&attr);
}

NestedMixedMutex::NestedMixedMutex() { makeRecursive(&raw_.mutex); }

NestedMixedMutex::NestedMixedMutex(int) { makeNormal(&raw_.mutex); }

NestedConditionalMutex::NestedConditionalMutex(bool recursive) {
  if (recursive) {
    makeRecursive(&raw_.mutex);
  } else {
    makeNormal(&raw_.mutex);
  }
}

NestedInheritedBase::NestedInheritedBase() { makeRecursive(&raw_.mutex); }

NestedInheritedBase::NestedInheritedBase(int) { makeNormal(&raw_.mutex); }

void NestedPeerMutex::makeRecursive() {
  pthread_mutex_destroy(&raw_.mutex);
  pthread::makeRecursive(&raw_.mutex);
}

NestedPeerMutex::NestedPeerMutex(NestedPeerMutex& other, int) {
  makeNormal(&raw_.mutex);
  other.makeRecursive();
}

void NestedSelfMutex::makeRecursive() { pthread::makeRecursive(&raw_.mutex); }

NestedSelfMutex::NestedSelfMutex() { makeRecursive(); }

NestedRedirectedMutex::NestedRedirectedMutex() {
  current_ = &recursive_;
  makeRecursive(&current_->mutex);
  makeNormal(&plain_.mutex);
  current_ = &plain_;
}

NestedRefMutex::NestedRefMutex(NestedRefRaw& raw) : ref_(raw) {
  makeRecursive(&ref_.mutex);
}

NestedReinitMutex::NestedReinitMutex() {
  makeRecursive(&raw_.mutex);
  pthread_mutex_destroy(&raw_.mutex);
  pthread_mutex_init(&raw_.mutex, nullptr);
}

NestedHelperMutex::NestedHelperMutex() { makeRecursive(&raw_.mutex); }

template <>
NestedTaggedMutex<NestedTaggedRecursiveRaw>::NestedTaggedMutex() {
  makeRecursive(&raw_.mutex);
}

template <>
NestedTaggedMutex<NestedTaggedNormalRaw>::NestedTaggedMutex() {
  makeNormal(&raw_.mutex);
}

NestedCopiedMutex::NestedCopiedMutex() { makeRecursive(&raw_.mutex); }

NestedCopiedMutex::NestedCopiedMutex(const NestedCopiedMutex&) {
  pthread_mutex_init(&raw_.mutex, nullptr);
}

NestedConstructedMutex::NestedConstructedMutex() { makeRecursive(&raw_.mutex); }

NestedUnpairedMutex::NestedUnpairedMutex() { makeRecursive(&raw_.mutex); }

NestedGlobalMutex::NestedGlobalMutex() { makeRecursive(&raw_.mutex); }

NestedGlobalPlainMutex::NestedGlobalPlainMutex() {
  pthread_mutex_init(&raw_.mutex, nullptr);
}

} // namespace pthread
