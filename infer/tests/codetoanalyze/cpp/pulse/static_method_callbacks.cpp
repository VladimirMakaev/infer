/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <functional>
#include <memory>
#include <mutex>
#include <pthread.h>

// static methods called through the library entry points that take a callable
namespace static_method_callbacks {

struct Callbacks {
  static void release(char* p) { free(p); }
  static void keep(char*) {}
  static void* deref(void* p) { return (void*)(long)*(int*)p; }
};

void raw_pointer_release_ok() {
  void (*f)(char*) = &Callbacks::release;
  f((char*)malloc(8));
}

void raw_pointer_keep_bad() {
  void (*f)(char*) = &Callbacks::keep;
  f((char*)malloc(8));
}

void function_release_ok() {
  std::function<void(char*)> f = &Callbacks::release;
  f((char*)malloc(8));
}

void function_keep_bad() {
  std::function<void(char*)> f = &Callbacks::keep;
  f((char*)malloc(8));
}

void unique_ptr_release_ok() {
  std::unique_ptr<char, void (*)(char*)> p((char*)malloc(8), &Callbacks::release);
}

void unique_ptr_keep_bad() {
  std::unique_ptr<char, void (*)(char*)> p((char*)malloc(8), &Callbacks::keep);
}

void shared_ptr_release_ok() { std::shared_ptr<char> p((char*)malloc(8), &Callbacks::release); }

void shared_ptr_keep_bad() { std::shared_ptr<char> p((char*)malloc(8), &Callbacks::keep); }

int* global_ptr;

struct Init {
  static void to_valid() {
    static int v;
    global_ptr = &v;
  }
  static void to_null() { global_ptr = nullptr; }
};

int call_once_valid_ok() {
  static std::once_flag flag;
  global_ptr = nullptr;
  std::call_once(flag, &Init::to_valid);
  return *global_ptr;
}

int call_once_null_bad() {
  static std::once_flag flag;
  static int v;
  global_ptr = &v;
  std::call_once(flag, &Init::to_null);
  return *global_ptr;
}

int pthread_create_valid_ok() {
  pthread_t thread;
  int x = 0;
  return pthread_create(&thread, nullptr, &Callbacks::deref, &x);
}

int pthread_create_null_bad() {
  pthread_t thread;
  return pthread_create(&thread, nullptr, &Callbacks::deref, nullptr);
}

} // namespace static_method_callbacks
