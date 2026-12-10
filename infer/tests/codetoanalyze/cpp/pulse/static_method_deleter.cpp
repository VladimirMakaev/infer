/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>

// Memory released in a destructor through a function pointer stored in a field. The address of a
// static member function is not null, and a call through it reaches the method when the caller
// knows which one it is, as for a function.
namespace static_method_deleter {

using Deleter = void (*)(char*);

struct Buffer {
  char* data;
  Deleter deleter;
  explicit Buffer(Deleter d) : data((char*)malloc(8)), deleter(d) {}
  Buffer(const Buffer&) = delete;
  Buffer& operator=(const Buffer&) = delete;
  ~Buffer() {
    if (deleter) {
      deleter(data);
    }
  }
};

struct Callbacks {
  static void keep(char*) {}
  static void release(char* p) { free(p); }
  static void dispose(char* p) { free(p); }
  static void dispose(int*) {}
  static void external(char*);
  static void optional(char*) __attribute__((weak));
  static int keep_one(char*) { return 1; }
  static int keep_two(char*) { return 2; }
};

extern "C" void keep_alias_target(char*) {}

struct Aliases {
  static void keep(char*) __attribute__((alias("keep_alias_target")));
};

struct KeepingOverloads {
  static void dispose(char*) {}
  static void dispose(int* p) { free(p); }
};

template <bool kRelease>
struct Policy {
  static void apply(char* p) {
    if (kRelease) {
      free(p);
    }
  }
};

static void keep_buffer(char*) {}
void external_function(char*);
void optional_function(char*) __attribute__((weak));
void keep_function_alias(char*) __attribute__((alias("keep_alias_target")));
static int keep_one_function(char*) { return 1; }
static int keep_two_function(char*) { return 2; }

void no_op_bad() { Buffer b(&Callbacks::keep); }

void release_ok() { Buffer b(&Callbacks::release); }

void null_deleter_bad() { Buffer b(nullptr); }

void free_function_no_op_bad() { Buffer b(keep_buffer); }

void no_op_pruned_bad() {
  Deleter d = &Callbacks::keep;
  if (d) {
    Buffer b(d);
  }
}

void release_pruned_ok() {
  Deleter d = &Callbacks::release;
  if (d) {
    Buffer b(d);
  }
}

// the overload and the instantiation that the address names are the ones called
void overload_release_ok() { Buffer b(&Callbacks::dispose); }

void overload_no_op_bad() { Buffer b(&KeepingOverloads::dispose); }

void template_release_ok() { Buffer b(&Policy<true>::apply); }

void template_no_op_bad() { Buffer b(&Policy<false>::apply); }

// a lambda converts to a static thunk whose body is a placeholder: its address is left unknown
void lambda_no_op_bad() {
  Buffer b([](char*) {});
}

// FP: the unknown address of the thunk may be null
void FP_lambda_release_ok() {
  Buffer b([](char* p) { free(p); });
}

// FN: once the address is known not to be null, the call through it is unknown and may release
void FN_lambda_no_op_pruned_bad() {
  Deleter d = [](char*) {};
  if (d) {
    Buffer b(d);
  }
}

// the address of an undefined weak method may be null
void undefined_weak_static_bad() { Buffer b(&Callbacks::optional); }

// FN: the address of a function is assumed not to be null, even of an undefined weak one
void FN_undefined_weak_function_bad() { Buffer b(&optional_function); }

// FP if the method releases: the address of a method without a definition is left unknown
void FP_undefined_static_deleter_ok() { Buffer b(&Callbacks::external); }

void undefined_function_deleter_ok() { Buffer b(&external_function); }

// an alias has no definition of its own: its address is left unknown, and may be null
void alias_static_bad() { Buffer b(&Aliases::keep); }

// FN: the address of a function is assumed not to be null, and the call through the alias is
// unknown, so it may release
void FN_alias_function_bad() { Buffer b(&keep_function_alias); }

// both evaluations of the address are the same value: the call is not reached
void equal_target_static_ok() {
  Deleter d = &Callbacks::keep;
  char* p = (char*)malloc(8);
  if (d != &Callbacks::keep) {
    d(p);
  } else {
    free(p);
  }
}

void equal_target_function_ok() {
  Deleter d = &keep_buffer;
  char* p = (char*)malloc(8);
  if (d != &keep_buffer) {
    d(p);
  } else {
    free(p);
  }
}

using IntDeleter = int (*)(char*);

// distinct functions have distinct addresses: the call is not reached
void distinct_static_ok() {
  IntDeleter d = &Callbacks::keep_one;
  char* p = (char*)malloc(8);
  if (d == &Callbacks::keep_two) {
    d(p);
  } else {
    free(p);
  }
}

void distinct_function_ok() {
  IntDeleter d = &keep_one_function;
  char* p = (char*)malloc(8);
  if (d == &keep_two_function) {
    d(p);
  } else {
    free(p);
  }
}

void direct_call_release_ok() {
  Deleter d = &Callbacks::release;
  char* p = (char*)malloc(8);
  if (d) {
    d(p);
  }
}

void direct_call_no_op_bad() {
  Deleter d = &Callbacks::keep;
  char* p = (char*)malloc(8);
  if (d) {
    d(p);
  }
}

// the constructor picks the deleter
struct OwnBuffer {
  char* data;
  Deleter deleter;
  static void release(char* p) { free(p); }
  OwnBuffer(int n) : data((char*)malloc(n)), deleter(release) {}
  OwnBuffer(const OwnBuffer&) = delete;
  OwnBuffer& operator=(const OwnBuffer&) = delete;
  ~OwnBuffer() {
    if (deleter) {
      deleter(data);
    }
  }
};

struct AddressBuffer {
  char* data;
  Deleter deleter;
  static void release(char* p) { free(p); }
  AddressBuffer(int n) : data((char*)malloc(n)), deleter(&AddressBuffer::release) {}
  AddressBuffer(const AddressBuffer&) = delete;
  AddressBuffer& operator=(const AddressBuffer&) = delete;
  ~AddressBuffer() {
    if (deleter) {
      deleter(data);
    }
  }
};

struct AssignedBuffer {
  char* data;
  Deleter deleter;
  static void release(char* p) { free(p); }
  AssignedBuffer(int n) : data((char*)malloc(n)), deleter(nullptr) { deleter = release; }
  AssignedBuffer(const AssignedBuffer&) = delete;
  AssignedBuffer& operator=(const AssignedBuffer&) = delete;
  ~AssignedBuffer() {
    if (deleter) {
      deleter(data);
    }
  }
};

struct KeepingBuffer {
  char* data;
  Deleter deleter;
  static void keep(char*) {}
  KeepingBuffer(int n) : data((char*)malloc(n)), deleter(keep) {}
  KeepingBuffer(const KeepingBuffer&) = delete;
  KeepingBuffer& operator=(const KeepingBuffer&) = delete;
  ~KeepingBuffer() {
    if (deleter) {
      deleter(data);
    }
  }
};

// the destructor never calls the deleter
struct KeptBuffer {
  char* data;
  Deleter deleter;
  KeptBuffer(int n) : data((char*)malloc(n)), deleter(keep_buffer) {}
  KeptBuffer(const KeptBuffer&) = delete;
  KeptBuffer& operator=(const KeptBuffer&) = delete;
  ~KeptBuffer() {}
};

void use(const OwnBuffer&);
void use(const AddressBuffer&);
void use(const AssignedBuffer&);
void use(const KeepingBuffer&);
void use(const KeptBuffer&);

void local_member_deleter_ok(int n) {
  OwnBuffer b(n);
  use(b);
}

void temporary_member_deleter_ok(int n) { use(OwnBuffer(n)); }

void address_of_member_deleter_ok(int n) {
  AddressBuffer b(n);
  use(b);
}

void assigned_member_deleter_ok(int n) {
  AssignedBuffer b(n);
  use(b);
}

void member_deleter_no_op_bad(int n) {
  KeepingBuffer b(n);
  use(b);
}

void destructor_never_releases_bad(int n) {
  KeptBuffer b(n);
  use(b);
}

#if __cplusplus >= 201703L
struct Holder {
  OwnBuffer buffer;
};

void use(const Holder&);

void aggregate_member_deleter_ok(int n) { use(Holder{n}); }
#endif

} // namespace static_method_deleter
