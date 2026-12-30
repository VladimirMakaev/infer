/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Unknown code cannot change a constexpr object of plain old data: it is constant before any code
// runs and after all code ends, and writing it is undefined behaviour, even after casting away
// its constness. Code can still change the mutable members and the union members of a constant,
// what it points to, objects behind pointers to const, and a constant being built or destroyed.

namespace unknown_call_constant_object {

struct Payload {
  int ref;
};

struct VTable {
  void (*shared_destroy)(Payload*);
};

void destroy_payload(Payload* p);

struct InlinedPolicy {
  static constexpr void (*shared_destroy)(Payload*) = nullptr;
};

struct SharedPolicy {
  static constexpr void (*shared_destroy)(Payload*) = &destroy_payload;
};

template <typename P>
const VTable* get_vtable() {
  static constexpr VTable kVTable = {P::shared_destroy};
  return &kVTable;
}

constexpr VTable kNamespaceTable = {nullptr};

// a handle pointing at a constant table of functions, the way gmock's matchers do: the payload is
// only used when the table says it is shared
template <typename P>
struct Handle {
  const VTable* vtable_;
  Payload* shared_;
  Handle() : vtable_(get_vtable<P>()), shared_(nullptr) {}
  explicit Handle(const VTable* t) : vtable_(t), shared_(nullptr) {}
  Handle(const Handle& other) : vtable_(other.vtable_), shared_(other.shared_) {
    if (is_shared()) {
      shared_->ref++;
    }
  }
  ~Handle() {
    if (is_shared()) {
      shared_->ref--;
    }
  }
  bool is_shared() const {
    return vtable_ != nullptr && vtable_->shared_destroy != nullptr;
  }
};

using Inlined = Handle<InlinedPolicy>;
using Shared = Handle<SharedPolicy>;

void consume(Inlined&& h); // unknown
void consume_shared(Shared&& h); // unknown

void no_unknown_call_ok() { Inlined h; }

void unknown_call_on_copy_ok() {
  Inlined h;
  Inlined copy(h);
  consume(static_cast<Inlined&&>(copy));
}

void consume_by_value(Inlined h) { consume(static_cast<Inlined&&>(h)); }

void pass_by_const_ref(const Inlined& h) { consume_by_value(h); }

// the unknown call is in a callee, where the table is not known to be a constant
void unknown_call_in_callee_ok() {
  Inlined h;
  pass_by_const_ref(h);
}

void namespace_table_unknown_call_ok() {
  Inlined h(&kNamespaceTable);
  Inlined copy(h);
  consume(static_cast<Inlined&&>(copy));
}

// the table says shared and the payload is null
void shared_table_null_payload_bad() { Shared h; }

void shared_table_null_payload_after_unknown_call_bad() {
  Shared h;
  Shared copy(h);
  consume_shared(static_cast<Shared&&>(copy));
}

struct IntView {
  const int* ro;
};

void write_through_cast(IntView* v); // unknown: may cast the constness away and write the int

// the int is not a constant, so writing it after a cast is allowed
void const_cast_write_through_unknown_callee_bad() {
  int x = 0;
  IntView v{&x};
  write_through_cast(&v);
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void write_view(IntView* v) { write_through_cast(v); }

void const_cast_write_in_callee_bad() {
  int x = 0;
  IntView v{&x};
  write_view(&v);
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

int global_counter;

void const_cast_write_global_through_unknown_callee_bad() {
  global_counter = 0;
  IntView v{&global_counter};
  write_through_cast(&v);
  if (global_counter != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

struct Counter {
  mutable int hits;
};

struct CounterView {
  const Counter* counter;
};

void bump(CounterView* v); // unknown: may increment the mutable member

void mutable_member_through_const_pointer_bad() {
  Counter counter{0};
  CounterView v{&counter};
  bump(&v);
  if (counter.hits != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

constexpr Counter kCounter = {0};

// a mutable member of a constant can change
void mutable_member_of_constant_bad() {
  const Counter* c = &kCounter;
  CounterView v{c};
  bump(&v);
  if (c->hits != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

struct Both {
  const int* ro;
  int* rw;
};

void write_rw(Both* b); // unknown: writes the int through the pointer to non-const

void aliased_through_non_const_bad() {
  int x = 0;
  Both b{&x, &x};
  write_rw(&b);
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

struct Config {
  int* const target;
};

int config_target;

constexpr Config kConfig = {&config_target};

struct ConfigView {
  const Config* config;
};

void write_config_target(ConfigView* v); // unknown: may write the int the constant points to

// a constant can point to memory that is not constant
void writable_behind_constant_bad() {
  config_target = 0;
  const Config* c = &kConfig;
  ConfigView v{c};
  write_config_target(&v);
  if (config_target != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

struct Table {
  int flag;
  int* pointer;
};

int table_value = 5;

constexpr Table kTable = {7, &table_value};

struct TableView {
  const Table* table;
};

void read_table(TableView* v); // unknown

int flag_after_unknown_call(const Table* t) {
  if (t->flag < 0) {
    return t->flag;
  }
  TableView v{t};
  read_table(&v);
  return t->flag;
}

int* pointer_after_unknown_call(const Table* t) {
  if (t->pointer == nullptr) {
    return nullptr;
  }
  TableView v{t};
  read_table(&v);
  return t->pointer;
}

// the callee returns the field of the constant, which its unknown call did not change
void returned_field_equals_constant_ok() {
  const Table* t = &kTable;
  int flag = flag_after_unknown_call(t);
  if (t->flag != flag) {
    int* p = nullptr;
    *p = 1;
  }
}

void returned_pointer_equals_constant_ok() {
  const Table* t = &kTable;
  int* pointer = pointer_after_unknown_call(t);
  if (t->pointer != pointer) {
    int* p = nullptr;
    *p = 1;
  }
}

struct Anonymous {
  union {
    mutable int counter;
    int other;
  };
};

constexpr Anonymous kAnonymous = {0};

void bump_anonymous(const Anonymous* a); // unknown: may bump the mutable member

void mutable_anonymous_member_of_constant_bad() {
  const Anonymous* a = &kAnonymous;
  bump_anonymous(a);
  if (a->counter != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// a constant can be written during its construction and its destruction, including by the
// functions its constructor and its destructor call

struct UnknownWriteInConstructorBad {
  int flag;
  UnknownWriteInConstructorBad();
};

extern const UnknownWriteInConstructorBad kConstructedByUnknown;

void set_flag(UnknownWriteInConstructorBad* object); // unknown

UnknownWriteInConstructorBad::UnknownWriteInConstructorBad() : flag(0) {
  if (this == &kConstructedByUnknown) {
    set_flag(this);
    if (flag != 0) {
      int* p = nullptr;
      *p = 1;
    }
  }
}

const UnknownWriteInConstructorBad kConstructedByUnknown;

struct UnknownWriteInDestructorBad {
  int flag;
  ~UnknownWriteInDestructorBad();
};

extern const UnknownWriteInDestructorBad kDestroyedByUnknown;

void set_flag(UnknownWriteInDestructorBad* object); // unknown

UnknownWriteInDestructorBad::~UnknownWriteInDestructorBad() {
  if (this == &kDestroyedByUnknown && flag == 0) {
    set_flag(this);
    if (flag != 0) {
      int* p = nullptr;
      *p = 1;
    }
  }
}

const UnknownWriteInDestructorBad kDestroyedByUnknown = {0};

struct KnownWriteInConstructorBad {
  int flag;
  KnownWriteInConstructorBad();
};

extern const KnownWriteInConstructorBad kConstructedByKnown;

void set_flag_if_zero(KnownWriteInConstructorBad* object) {
  if (object->flag == 0) {
    object->flag = 1;
  }
}

KnownWriteInConstructorBad::KnownWriteInConstructorBad() : flag(0) {
  if (this == &kConstructedByKnown) {
    set_flag_if_zero(this);
    if (flag != 0) {
      int* p = nullptr;
      *p = 1;
    }
  }
}

const KnownWriteInConstructorBad kConstructedByKnown;

struct KnownWriteInDestructorBad {
  int flag;
  ~KnownWriteInDestructorBad();
};

extern const KnownWriteInDestructorBad kDestroyedByKnown;

void set_flag_if_zero(KnownWriteInDestructorBad* object) {
  if (object->flag == 0) {
    object->flag = 1;
  }
}

KnownWriteInDestructorBad::~KnownWriteInDestructorBad() {
  if (this == &kDestroyedByKnown && flag == 0) {
    set_flag_if_zero(this);
    if (flag != 0) {
      int* p = nullptr;
      *p = 1;
    }
  }
}

const KnownWriteInDestructorBad kDestroyedByKnown = {0};

// writing the active member of a union changes what its other members read

struct ActiveMember {
  mutable int flag;
  int trailing;
};

struct InactiveMember {
  int flag;
};

union Members {
  ActiveMember active;
  InactiveMember inactive;
};

constexpr Members kMembers = {{0, 9}};

struct MembersView {
  const Members* members;
};

void write_active(MembersView* v); // unknown: may write the mutable flag of the active member

void common_initial_sequence_bad() {
  const Members* m = &kMembers;
  if (m->inactive.flag == 0) {
    MembersView v{m};
    write_active(&v);
    if (m->inactive.flag != 0) {
      int* p = nullptr;
      *p = 1;
    }
  }
}

void wrapped_write_active(MembersView* v) { write_active(v); }

void common_initial_sequence_in_callee_bad() {
  const Members* m = &kMembers;
  if (m->inactive.flag == 0) {
    MembersView v{m};
    wrapped_write_active(&v);
    if (m->inactive.flag != 0) {
      int* p = nullptr;
      *p = 1;
    }
  }
}

// the callee returns the element or the pointee it reads after its unknown call, which the
// caller reads too

struct Flags {
  int values[2];
};

struct FlagsView {
  const Flags* flags;
};

constexpr Flags kFlags = {{7, 9}};

void read_flags(FlagsView* v); // unknown

int value_after_unknown_call(const Flags* f, int i) {
  if (f->values[i] < 0) {
    return f->values[i];
  }
  FlagsView v{f};
  read_flags(&v);
  return f->values[i];
}

int first_value_after_unknown_call(const Flags* f) {
  if (f->values[0] < 0) {
    return f->values[0];
  }
  FlagsView v{f};
  read_flags(&v);
  return f->values[0];
}

void returned_element_equals_element_ok() {
  const Flags* f = &kFlags;
  if (f->values[0] != 7) {
    return;
  }
  int value = value_after_unknown_call(f, 0);
  if (f->values[0] != value) {
    int* p = nullptr;
    *p = 1;
  }
}

void returned_first_element_equals_element_ok() {
  const Flags* f = &kFlags;
  if (f->values[0] != 7) {
    return;
  }
  int value = first_value_after_unknown_call(f);
  if (f->values[0] != value) {
    int* p = nullptr;
    *p = 1;
  }
}

int pointee_after_unknown_call(const Config* c) {
  if (*c->target < 0) {
    return *c->target;
  }
  ConfigView v{c};
  write_config_target(&v);
  return *c->target;
}

void returned_pointee_equals_pointee_ok() {
  const Config* c = &kConfig;
  int value = pointee_after_unknown_call(c);
  if (*c->target != value) {
    int* p = nullptr;
    *p = 1;
  }
}

} // namespace unknown_call_constant_object
