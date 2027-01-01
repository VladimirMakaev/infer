/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <new>

namespace recency_limit_eviction {

// Pulse keeps a bounded number of edges per address (--pulse-recency-limit,
// 32 by default). When a callee's summary contributes that many edges to an
// address, applying it must still keep the caller's own edges, here the
// uninitialized state of y. 31 byte stores plus the word store make 32.

typedef unsigned long long Word;
struct Record {
  Word x, y, a, b, c, d, e, f;
};

void write_31_edges(Record* r) {
  unsigned char* b = reinterpret_cast<unsigned char*>(r);
  b[16] = 0;
  b[17] = 0;
  b[18] = 0;
  b[19] = 0;
  b[20] = 0;
  b[21] = 0;
  b[22] = 0;
  b[23] = 0;
  b[24] = 0;
  b[25] = 0;
  b[26] = 0;
  b[27] = 0;
  b[28] = 0;
  b[29] = 0;
  b[30] = 0;
  b[31] = 0;
  b[32] = 0;
  b[33] = 0;
  b[34] = 0;
  b[35] = 0;
  b[36] = 0;
  b[37] = 0;
  b[38] = 0;
  b[39] = 0;
  b[40] = 0;
  b[41] = 0;
  b[42] = 0;
  b[43] = 0;
  b[44] = 0;
  b[45] = 0;
  reinterpret_cast<Word*>(r)[0] = 1;
}

void write_32_edges(Record* r) {
  unsigned char* b = reinterpret_cast<unsigned char*>(r);
  b[16] = 0;
  b[17] = 0;
  b[18] = 0;
  b[19] = 0;
  b[20] = 0;
  b[21] = 0;
  b[22] = 0;
  b[23] = 0;
  b[24] = 0;
  b[25] = 0;
  b[26] = 0;
  b[27] = 0;
  b[28] = 0;
  b[29] = 0;
  b[30] = 0;
  b[31] = 0;
  b[32] = 0;
  b[33] = 0;
  b[34] = 0;
  b[35] = 0;
  b[36] = 0;
  b[37] = 0;
  b[38] = 0;
  b[39] = 0;
  b[40] = 0;
  b[41] = 0;
  b[42] = 0;
  b[43] = 0;
  b[44] = 0;
  b[45] = 0;
  b[46] = 0;
  reinterpret_cast<Word*>(r)[0] = 1;
}

Word callee_edges_at_limit_keep_y_bad() {
  Record r;
  write_32_edges(&r);
  return r.y;
}

Word callee_edges_below_limit_keep_y_bad() {
  Record r;
  write_31_edges(&r);
  return r.y;
}

Word callee_edges_at_limit_written_y_ok() {
  Record r;
  r.y = 7;
  write_32_edges(&r);
  return r.y;
}

// A method that resets more than twice the limit of members drops its oldest
// edges on this, so its summary forgets some members it wrote. The caller's
// values for these members must not come back.

#define P8(p) *p##0, *p##1, *p##2, *p##3, *p##4, *p##5, *p##6, *p##7
#define W8(x)     \
  x##0 = &global; \
  x##1 = &global; \
  x##2 = &global; \
  x##3 = &global; \
  x##4 = &global; \
  x##5 = &global; \
  x##6 = &global; \
  x##7 = &global
#define W64 \
  W8(a);    \
  W8(b);    \
  W8(c);    \
  W8(d);    \
  W8(e);    \
  W8(f);    \
  W8(g);    \
  W8(h)

int global;

struct Settings {
  int P8(a), P8(b), P8(c), P8(d), P8(e), P8(f), P8(g), P8(h);
  int* y;
  void reset64();
  void reset65();
};

void Settings::reset64() { W64; }

void Settings::reset65() {
  W64;
  y = &global;
}

int reset64_overwrites_null_ok(Settings& s) {
  s.a0 = nullptr;
  s.reset64();
  return *s.a0;
}

int reset65_overwrites_null_ok(Settings& s) {
  s.a0 = nullptr;
  s.reset65();
  return *s.a0;
}

#define F8(p) p##0, p##1, p##2, p##3, p##4, p##5, p##6, p##7
#define Z8(x) \
  x##0 = 0;   \
  x##1 = 0;   \
  x##2 = 0;   \
  x##3 = 0;   \
  x##4 = 0;   \
  x##5 = 0;   \
  x##6 = 0;   \
  x##7 = 0

struct Members {
  int F8(a), F8(b), F8(c), F8(d);
  int y;
  int* p;
  void zero32();
};

void Members::zero32() {
  Z8(a);
  Z8(b);
  Z8(c);
  Z8(d);
}

void zero32_members(Members* m) {
  Z8(m->a);
  Z8(m->b);
  Z8(m->c);
  Z8(m->d);
}

int function32_keep_y_bad() {
  Members m;
  zero32_members(&m);
  return m.y;
}

// analyzing a member function also reads *this as a whole, so writing 32
// members leaves 33 edges on the object, past the limit, but none is dropped
int method32_keep_y_bad() {
  Members m;
  m.zero32();
  return m.y;
}

// same, the edge from p to the allocation is kept
void heap_method32_keep_allocation_ok() {
  Members* m = new Members;
  m->p = new int(1);
  m->zero32();
  delete m->p;
  delete m;
}

// A constructor must find in its body what it initialized, however many
// members it writes in between, or what it reads of them again becomes part
// of its precondition, which the uninitialized object of the caller fails.

#define F72 F8(a), F8(b), F8(c), F8(d), F8(e), F8(f), F8(g), F8(h), F8(i)
#define Z72 \
  Z8(a);    \
  Z8(b);    \
  Z8(c);    \
  Z8(d);    \
  Z8(e);    \
  Z8(f);    \
  Z8(g);    \
  Z8(h);    \
  Z8(i)

struct Buffer {
  int* begin = nullptr;
  int* end = nullptr;
  int* capacity = nullptr;
  bool full() const { return end == capacity; }
};

struct BufferLast {
  int F72;
  Buffer buffer;
  bool full;
  BufferLast() {
    Z72;
    full = buffer.full();
  }
};

void construct_buffer_last_ok() { BufferLast object; }

// the base constructor read buffer last, so its summary still has it
struct BufferLastDerived : BufferLast {
  bool same;
  BufferLastDerived() { same = full == buffer.full(); }
};

void construct_buffer_last_derived_ok() { BufferLastDerived object; }

// what the constructor wrote last is in its summary
struct NullLast {
  int F72;
  int* pointer;
  NullLast() {
    Z72;
    pointer = nullptr;
  }
};

int construct_then_dereference_null_bad() {
  NullLast object;
  return *object.pointer;
}

struct ValueLast {
  int F72;
  int value;
  ValueLast() {
    Z72;
    value = 42;
  }
};

struct HoldsValueLast {
  ValueLast member;
  int copy;
  HoldsValueLast() { copy = member.value; }
};

void construct_member_then_read_ok() { HoldsValueLast object; }

// A method called on the object under construction that writes more than
// twice the limit of members has a summary that forgot some of its writes,
// so the constructor forgets its own value for them, as before.
struct ResetsPointer {
  int F72;
  int target;
  int* pointer;
  int copy;
  void reset() {
    pointer = &target;
    Z72;
  }
  ResetsPointer() : target(42), pointer(nullptr) {
    reset();
    copy = *pointer;
  }
};

void FP_construct_resets_pointer_ok() { ResetsPointer object; }

struct ResetsPointerToNull {
  int F72;
  int target;
  int* pointer;
  int copy;
  void reset() {
    pointer = nullptr;
    Z72;
  }
  ResetsPointerToNull() : target(42), pointer(&target) {
    reset();
    copy = *pointer;
  }
};

// the dereference of null is missed: the constructor forgets that reset()
// wrote null, and reports the read of pointer as uninitialized instead
void FN_construct_resets_pointer_to_null_bad() { ResetsPointerToNull object; }

struct RawBuffer {
  int* begin;
  int* end;
  int* capacity;
  bool full() const { return end == capacity; }
};

struct RawBufferLast {
  int F72;
  RawBuffer buffer;
  bool full;
  RawBufferLast() {
    Z72;
    full = buffer.full();
  }
};

void construct_raw_buffer_last_bad() { RawBufferLast object; }

struct UnsetLast {
  int F72;
  Buffer buffer;
  int unset;
  int copy;
  UnsetLast() {
    Z72;
    copy = unset;
  }
};

void construct_unset_last_bad() { UnsetLast object; }

struct Fields {
  int F72;
  RawBuffer buffer;
  bool full;
  void init() {
    buffer.begin = nullptr;
    buffer.end = nullptr;
    buffer.capacity = nullptr;
    Z72;
    full = buffer.full();
  }
};

// outside of a constructor, the limit still applies: by the time init() reads
// buffer again, it no longer knows that it wrote it
void FP_init_fields_ok() {
  Fields object;
  object.init();
}

// A member that the constructor accesses again after writing many others is
// in its precondition as before, so that callers apply the constructor to
// their own cell for it.

int target;

struct Rewrite {
  int* pointer;
  int F72;
  explicit Rewrite(int* p) : pointer(p) {}
  Rewrite(int* p, int) {
    pointer = p;
    Z72;
    pointer = p;
  }
};

int saved_alias_then_reconstruct_null_bad() {
  Rewrite object(&target);
  int** saved = &object.pointer;
  new (&object) Rewrite(nullptr, 0);
  return **saved;
}

int saved_alias_then_reconstruct_ok() {
  Rewrite object(nullptr);
  int** saved = &object.pointer;
  new (&object) Rewrite(&target, 0);
  return **saved;
}

int reconstruct_then_dereference_null_bad() {
  Rewrite object(&target);
  new (&object) Rewrite(nullptr, 0);
  return *object.pointer;
}

struct Compares {
  int member;
  int F72;
  Compares(int* expected, int* output, bool invert) {
    member = 42;
    Z72;
    if ((&member == expected) == invert) {
      *output = 1;
    }
  }
};

void compare_distinct_addresses_ok() {
  int expected = 0;
  Compares object(&expected, nullptr, true);
}

void compare_distinct_addresses_bad() {
  int expected = 0;
  Compares object(&expected, nullptr, false);
}

} // namespace recency_limit_eviction
