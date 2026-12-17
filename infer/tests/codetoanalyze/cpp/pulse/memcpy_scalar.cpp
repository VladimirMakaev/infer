/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstring>

namespace memcpy_scalar {

struct Node {
  unsigned char tag;
  int count;
};

struct Extra {
  int zoom;
};

template <class T>
struct Owner {
  T* p = nullptr;
  T* get() const { return p; }
  ~Owner() { delete p; }
};

// the node holds extra data when its first byte, the tag, is 255
struct Holder {
  Owner<Node> slot;

  const Extra* extra() const {
    const Node* n = slot.get();
    if (n == nullptr) {
      return nullptr;
    }
    unsigned char tag;
    std::memcpy(&tag, n, 1);
    return tag == 255 ? reinterpret_cast<const Extra*>(n) : nullptr;
  }

  const Extra* extra_sizeof() const {
    const Node* n = slot.get();
    if (n == nullptr) {
      return nullptr;
    }
    unsigned char tag;
    std::memcpy(&tag, n, sizeof tag);
    return tag == 255 ? reinterpret_cast<const Extra*>(n) : nullptr;
  }

  const Extra* extra_counted() const {
    const Node* n = slot.get();
    if (n == nullptr) {
      return nullptr;
    }
    int count;
    std::memcpy(&count, &n->count, sizeof count);
    return count != 0 ? reinterpret_cast<const Extra*>(n) : nullptr;
  }
};

const Holder& get_holder();

int repeated_guarded_call_ok(const Holder& h) { return h.extra() ? h.extra()->zoom : 0; }

int repeated_guarded_call_unknown_holder_ok() {
  const Holder& h = get_holder();
  return h.extra() ? h.extra()->zoom : 0;
}

int repeated_guarded_call_sizeof_ok(const Holder& h) {
  return h.extra_sizeof() ? h.extra_sizeof()->zoom : 0;
}

int repeated_guarded_call_field_copy_ok(const Holder& h) {
  return h.extra_counted() ? h.extra_counted()->zoom : 0;
}

int empty_holder_bad() {
  Holder h;
  return h.extra()->zoom;
}

int tag_zero_bad() {
  Holder h;
  h.slot.p = new Node{0, 0};
  return h.extra()->zoom;
}

int inverted_guard_bad() {
  const Holder& h = get_holder();
  return h.extra() ? 0 : h.extra()->zoom;
}

int unchecked_call_unknown_holder_bad() { return get_holder().extra()->zoom; }

// null exactly when the caller's holder is empty or its tag is not 255
int unchecked_call_latent(const Holder& h) { return h.extra()->zoom; }

int tag_zero_into_unchecked_call_bad() {
  Holder h;
  h.slot.p = new Node{0, 0};
  return unchecked_call_latent(h);
}

int tag_set_into_unchecked_call_ok() {
  Holder h;
  h.slot.p = new Node{255, 0};
  return unchecked_call_latent(h);
}

struct Rec {
  unsigned char kind;
  int count;
};

int field_copy_ok() {
  Rec r{7, 1};
  int c;
  std::memcpy(&c, &r.count, sizeof c);
  if (c == 0) {
    int* q = nullptr;
    return *q;
  }
  return c;
}

int field_copy_zero_bad() {
  Rec r{7, 0};
  int c;
  std::memcpy(&c, &r.count, sizeof c);
  if (c == 0) {
    int* q = nullptr;
    return *q;
  }
  return c;
}

int first_byte_copy_ok() {
  Rec r{9, 5};
  unsigned char k;
  std::memcpy(&k, &r, 1);
  if (k == 0) {
    int* q = nullptr;
    return *q;
  }
  return k;
}

int first_byte_copy_zero_bad() {
  Rec r{0, 5};
  unsigned char k;
  std::memcpy(&k, &r, 1);
  if (k == 0) {
    int* q = nullptr;
    return *q;
  }
  return k;
}

int memmove_field_copy_ok() {
  Rec r{7, 1};
  int c;
  std::memmove(&c, &r.count, sizeof c);
  if (c == 0) {
    int* q = nullptr;
    return *q;
  }
  return c;
}

int local_copy_ok() {
  int v = 3;
  int w;
  std::memcpy(&w, &v, sizeof w);
  if (w != 3) {
    int* q = nullptr;
    return *q;
  }
  return w;
}

int null_source_bad() {
  const Rec* r = nullptr;
  int c;
  std::memcpy(&c, &r->count, sizeof c);
  return c;
}

struct Four {
  unsigned char b0, b1, b2, b3;
};

// the first byte is 0 but the int also spans b1 == 1
int wide_copy_of_bytes_bad() {
  Four f{0, 1, 0, 0};
  unsigned char first = *reinterpret_cast<unsigned char*>(&f);
  if (first != 0) {
    return 0;
  }
  int x;
  std::memcpy(&x, &f, sizeof x);
  if (x != 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// the first byte of an int holding 256 is 0 on little-endian targets
int narrow_copy_of_int_bad() {
  int v = 256;
  unsigned char c;
  std::memcpy(&c, &v, 1);
  if (c == 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// the bits of a float are not its value
int int_copy_of_float_bad() {
  float f = 1.0f;
  int bits;
  std::memcpy(&bits, &f, sizeof bits);
  if (bits != 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

struct Bits {
  unsigned char tag : 4;
  unsigned char rest : 4;
};

// the first byte holds both bit-fields
int bit_field_first_member_bad() {
  Bits b;
  b.tag = 15;
  b.rest = 1;
  unsigned char t;
  std::memcpy(&t, &b, 1);
  if (t != 15) {
    int* q = nullptr;
    return *q;
  }
  return t;
}

struct Dynamic {
  virtual ~Dynamic() {}
  unsigned char tag;
};

// the first bytes hold the vtable pointer, not the tag
int vtable_first_bytes_bad() {
  Dynamic d;
  d.tag = 255;
  unsigned char t;
  std::memcpy(&t, &d, 1);
  if (t != 255) {
    int* q = nullptr;
    return *q;
  }
  return t;
}

// the first byte was written through a cast, not through the field
int cast_view_write_bad() {
  Rec r{0, 5};
  *reinterpret_cast<unsigned char*>(&r) = 9;
  unsigned char k;
  std::memcpy(&k, &r, 1);
  if (k == 9) {
    int* q = nullptr;
    return *q;
  }
  return k;
}

const Extra* extra_of_storage(const void* p) {
  if (p == nullptr) {
    return nullptr;
  }
  unsigned char tag;
  std::memcpy(&tag, p, 1);
  return tag == 255 ? static_cast<const Extra*>(p) : nullptr;
}

// FP: a source typed only as [const void*] gives the copy no type to read
int FP_repeated_guarded_call_untyped_source_ok(const void* p) {
  return extra_of_storage(p) ? extra_of_storage(p)->zoom : 0;
}

struct TagBase {
  unsigned char tag;
};

struct Derived : TagBase {
  int count;
};

const Extra* extra_of_derived(const Derived* d) {
  if (d == nullptr) {
    return nullptr;
  }
  unsigned char tag;
  std::memcpy(&tag, d, 1);
  return tag == 255 ? reinterpret_cast<const Extra*>(d) : nullptr;
}

// FP: records with a base class are not read, even when the base's first field is first
int FP_repeated_guarded_call_derived_ok(const Derived* d) {
  return extra_of_derived(d) ? extra_of_derived(d)->zoom : 0;
}

// a pointer's type says nothing of the object it points to: the first byte of 256 is 0
int byte_view_through_untyped_pointer_bad() {
  unsigned int word = 256;
  const void* storage = &word;
  const auto* view = static_cast<const unsigned char*>(storage);
  unsigned char byte;
  std::memcpy(&byte, view, 1);
  if (byte == 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// writing one byte through a view leaves the other bytes of the word alone
int byte_view_destination_bad() {
  unsigned int word = 256;
  auto* view = reinterpret_cast<unsigned char*>(&word);
  const unsigned char zero = 0;
  std::memcpy(view, &zero, 1);
  if (word == 256) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

struct Writer {
  static void memcpy(unsigned char* p) { *p = 0; }
};

// a method that happens to be called memcpy writes one byte of the word: 0x1ff becomes 0x100
int same_name_method_narrow_store_bad() {
  unsigned int word = 0x1ff;
  Writer::memcpy(reinterpret_cast<unsigned char*>(&word));
  unsigned int dst;
  std::memcpy(&dst, &word, sizeof dst);
  if (dst == 0x100) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// FN: the caller writes the tag through a byte view, but the summary of the accessor reads the
// tag field, which Pulse keeps apart from that view. Tracking typed byte views across calls, as
// the byte-storage views of commit fe77ddc5 do, would report it.
int FN_byte_view_write_then_accessor_bad() {
  Holder h;
  h.slot.p = new Node{255, 0};
  *reinterpret_cast<unsigned char*>(h.slot.p) = 0;
  return h.extra()->zoom;
}

} // namespace memcpy_scalar
