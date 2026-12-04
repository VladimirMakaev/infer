/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>

// procedures in this namespace are not analysed (see the Makefile)
namespace skip_procedures {
struct StaticDeleterKeeper {
  static void keep(void*) {}
};
} // namespace skip_procedures

// calls to procedures in this namespace are modelled as unknown calls (see .inferconfig)
namespace model_skip_procedures {
void keep(void*) {}
} // namespace model_skip_procedures

namespace static_method_deleter {

// releases its buffer through the deleter it is given, if there is one
struct Buffer {
  using Deleter = void (*)(char*);
  char* data;
  Deleter deleter;

  static void release(char* p) { free(p); }
  static void keep(char*) {}

  explicit Buffer(Deleter d) : data((char*)malloc(8)), deleter(d) {}
  ~Buffer() {
    if (deleter) {
      deleter(data);
    }
  }
};

// chooses its own deleter
struct OwnBuffer {
  using Deleter = void (*)(char*);
  char* data;
  Deleter deleter;

  static void release(char* p) { free(p); }

  OwnBuffer() : data((char*)malloc(8)), deleter(release) {}
  ~OwnBuffer() {
    if (deleter) {
      deleter(data);
    }
  }
};

template <typename T>
struct TypedBuffer {
  using Deleter = void (*)(T*);
  T* data;
  Deleter deleter;

  static void release(T* p) { free(p); }

  TypedBuffer() : data((T*)malloc(sizeof(T))), deleter(&TypedBuffer::release) {}
  ~TypedBuffer() {
    if (deleter) {
      deleter(data);
    }
  }
};

struct Wrapper {
  OwnBuffer buffer;
};

void use(const Buffer&);
void use(const OwnBuffer&);
void use(const TypedBuffer<int>&);
void use(const Wrapper&);

void local_static_deleter_ok() {
  Buffer b(Buffer::release);
  use(b);
}

void temporary_address_of_static_deleter_ok() { use(Buffer(&Buffer::release)); }

void constructor_static_deleter_ok() {
  OwnBuffer b;
  use(b);
}

void temporary_constructor_static_deleter_ok() { use(OwnBuffer()); }

void aggregate_constructor_static_deleter_ok() { use(Wrapper{}); }

void template_constructor_static_deleter_ok() {
  TypedBuffer<int> b;
  use(b);
}

void no_deleter_bad() {
  Buffer b(nullptr);
  use(b);
}

void static_deleter_keeps_buffer_bad() {
  Buffer b(Buffer::keep);
  use(b);
}

// Before C++17 the temporary is copied by an elidable copy. When a copy and its source share a
// static deleter, it is followed in neither, as the copy may be elided; the leak is then reported
// before C++17 as when the deleter was unknown. There is no copy in C++17.
void FP_copy_from_temporary_static_deleter_ok() {
  OwnBuffer b = OwnBuffer();
  use(b);
}

void FP_aggregate_copy_from_temporary_static_deleter_ok() { use(Wrapper{OwnBuffer()}); }

OwnBuffer make_own_buffer() {
  OwnBuffer b;
  return b;
}

// the returned copy shares the deleter with the local, so it is followed in neither
void FP_returned_local_static_deleter_ok() {
  OwnBuffer b = make_own_buffer();
  use(b);
}

// both objects release the same buffer; the deleter they share is followed in neither, so this is
// reported as a leak, as when the deleter was unknown
void copied_static_deleter_bad() {
  OwnBuffer a;
  OwnBuffer b = a;
  use(a);
  use(b);
}

// the deleter is stored by aggregate initialization, with no constructor and no other call
namespace aggregate {

using Deleter = void (*)(void*);

void keep_free(void*) {}

struct Buffer {
  static void release(void* p) { free(p); }
  static void keep(void*) {}
  void* data;
  Deleter deleter;
  ~Buffer() {
    if (deleter) {
      deleter(data);
    }
  }
};

void static_release_ok() { Buffer b{malloc(8), &Buffer::release}; }

void static_keep_bad() { Buffer b{malloc(8), &Buffer::keep}; }

void free_keep_bad() { Buffer b{malloc(8), &keep_free}; }

void null_deleter_bad() { Buffer b{malloc(8), nullptr}; }

struct Optional {
  static void release(void*) __attribute__((weak));
};

// the address of a weak method that is defined nowhere is null
void weak_undefined_static_deleter_bad() { Buffer b{malloc(8), &Optional::release}; }

struct Elsewhere {
  static void release(void*);
};

// the body of the deleter is not analysed, so it may keep the buffer
void undefined_static_deleter_bad() { Buffer b{malloc(8), &Elsewhere::release}; }

void opaque_keep(void*);

extern Deleter opaque_deleter;

void free_buffer(void* p) { free(p); }

void relay_to_opaque_deleter(void* p) { opaque_deleter(p); }

struct Forwarding {
  static void to_unknown(void* p) { opaque_keep(p); }
  static void to_release(void* p) { free_buffer(p); }
  static void to_unresolved_pointer(void* p) { opaque_deleter(p); }
  static void to_relay(void* p) { relay_to_opaque_deleter(p); }
  static void to_reassigned_pointer(void* p) {
    Deleter d = &Buffer::keep;
    d = opaque_deleter;
    d(p);
  }
  static void to_model_skipped(void* p) { model_skip_procedures::keep(p); }
};

// the deleter delegates to a function that is not analysed, so it may keep the buffer
void forwarding_to_unknown_deleter_bad() { Buffer b{malloc(8), &Forwarding::to_unknown}; }

void forwarding_to_release_deleter_ok() { Buffer b{malloc(8), &Forwarding::to_release}; }

// the deleter calls a function pointer that is not resolved, directly, through another function
// or after reassigning it, so it may keep the buffer
void forwarding_to_unresolved_pointer_deleter_bad() {
  Buffer b{malloc(8), &Forwarding::to_unresolved_pointer};
}

void forwarding_through_relay_deleter_bad() { Buffer b{malloc(8), &Forwarding::to_relay}; }

void forwarding_to_reassigned_pointer_deleter_bad() {
  Buffer b{malloc(8), &Forwarding::to_reassigned_pointer};
}

// the deleter calls a function whose calls are modelled as unknown (see .inferconfig)
void forwarding_to_model_skipped_deleter_bad() {
  Buffer b{malloc(8), &Forwarding::to_model_skipped};
}

} // namespace aggregate

// the analysis of the deleter is skipped (see skip_procedures in the Makefile), so its effects are
// unknown
void skipped_static_deleter_bad() {
  aggregate::Buffer b{malloc(8), &skip_procedures::StaticDeleterKeeper::keep};
}

// The destructor sees whether it destroys the object that was constructed. A copy is not merged
// with its source, so the source is destroyed with its own identity.
struct SelfCheck {
  SelfCheck* self;
  SelfCheck() : self(this) {}
  ~SelfCheck() {
    if (self == this) {
      int* p = nullptr;
      *p = 1;
    }
  }
};

SelfCheck returned_self_check_bad() {
  SelfCheck x;
  return x;
}

void temporary_self_check_bad() { SelfCheck x = SelfCheck(); }

// owners with a base, a class member or a defaulted copy constructor, copied from a temporary
// before C++17: the deleter they share is followed in neither
namespace owners {

struct Empty {};

struct Member {
  Member() {}
  ~Member() {}
};

struct WithBase : Empty {
  static void release(void* p) { free(p); }
  void* p = malloc(8);
  void (*cb)(void*) = &WithBase::release;
  ~WithBase() { cb(p); }
};

struct WithMember {
  static void release(void* p) { free(p); }
  void* p = malloc(8);
  void (*cb)(void*) = &WithMember::release;
  Member member;
  ~WithMember() { cb(p); }
};

struct Defaulted {
  static void release(void* p) { free(p); }
  void* p = malloc(8);
  void (*cb)(void*) = &Defaulted::release;
  Defaulted() = default;
  Defaulted(const Defaulted&) = default;
  ~Defaulted() { cb(p); }
};

void with_base_ok() { WithBase x = WithBase(); }

void with_member_ok() { WithMember x = WithMember(); }

void defaulted_copy_ok() { Defaulted x = Defaulted(); }

} // namespace owners

namespace copies {

// a copy or a move initializes its deleter from its source, so the two compare equal
struct Plain {
  using Deleter = void (*)(void*);
  Deleter deleter;
  static void keep(void*) {}
  explicit Plain(Deleter d) : deleter(d) {}
  Plain(const Plain& source) : deleter(source.deleter) {}
  Plain(Plain&& source) : deleter(source.deleter) {}
};

void copy_keeps_equal_deleter_ok() {
  Plain source{&Plain::keep};
  Plain copy(source);
  if (source.deleter != copy.deleter) {
    int* p = nullptr;
    *p = 1;
  }
  copy.deleter = nullptr;
}

void move_keeps_equal_deleter_ok() {
  Plain source{&Plain::keep};
  Plain moved(static_cast<Plain&&>(source));
  if (source.deleter != moved.deleter) {
    int* p = nullptr;
    *p = 1;
  }
}

// the copy's deleter also stays equal to a pointer to the method held outside the two objects
void copy_keeps_deleter_equal_to_pointer_ok() {
  Plain::Deleter d = &Plain::keep;
  Plain source{d};
  Plain copy(source);
  if (d != copy.deleter) {
    int* p = nullptr;
    *p = 1;
  }
  copy.deleter = nullptr;
}

// the deleter is stored in a member of the owner, or in a block the owner allocates, which its
// copy constructor initializes from the source's: it is followed in neither, as for a deleter
// stored in the owner itself
struct Slot {
  void (*deleter)(void*);
};

struct Nested {
  static void release(void* p) { free(p); }
  void* data;
  Slot slot;
  Nested() : data(malloc(8)), slot{&release} {}
  Nested(const Nested& source) : data(source.data), slot{source.slot.deleter} {}
  ~Nested() {
    if (slot.deleter) {
      slot.deleter(data);
    }
  }
};

void FP_nested_copy_from_temporary_static_deleter_ok() { Nested x = Nested(); }

Nested make_nested() {
  Nested x;
  return x;
}

void FP_nested_returned_local_static_deleter_ok() { Nested x = make_nested(); }

struct Impl {
  void (*deleter)(void*);
};

struct Indirect {
  static void release(void* p) { free(p); }
  void* data;
  Impl* impl;
  Indirect() : data(malloc(8)), impl(new Impl{&release}) {}
  Indirect(const Indirect& source)
      : data(source.data), impl(new Impl{source.impl->deleter}) {}
  ~Indirect() {
    if (impl != nullptr && impl->deleter) {
      impl->deleter(data);
    }
    delete impl;
  }
};

void FP_indirect_copy_from_temporary_static_deleter_ok() { Indirect x = Indirect(); }

Indirect make_indirect() {
  Indirect x;
  return x;
}

void FP_indirect_returned_local_static_deleter_ok() { Indirect x = make_indirect(); }

} // namespace copies

// More static deleters reach one destructor than it is specialized for: past the limit (20), the
// destructor's general summary is used, where the call through the deleter is unknown and may not
// be made. So the buffer that keep leaves is reported, and so is the one of the last releasing
// deleter past the limit, which cannot be told apart there.
namespace saturation {

using Deleter = void (*)(void*);

#define TWENTY_FIVE(M)                                                                         \
  M(0) M(1) M(2) M(3) M(4) M(5) M(6) M(7) M(8) M(9) M(10) M(11) M(12) M(13) M(14) M(15) M(16) \
      M(17) M(18) M(19) M(20) M(21) M(22) M(23) M(24)
#define RELEASE(i)                                                                             \
  static void release##i(void* p) { free(p); }
#define USE_RELEASE(i)                                                                         \
  { Buffer b{malloc(8), &Buffer::release##i}; }

struct Buffer {
  static void keep(void*) {}
  TWENTY_FIVE(RELEASE)
  void* data;
  Deleter deleter;
  ~Buffer() {
    if (deleter) {
      deleter(data);
    }
  }
};

void static_deleter_past_specialization_limit_bad() {
  TWENTY_FIVE(USE_RELEASE)
  { Buffer b{malloc(8), &Buffer::keep}; }
}

#undef USE_RELEASE
#undef RELEASE
#undef TWENTY_FIVE

} // namespace saturation

} // namespace static_method_deleter
