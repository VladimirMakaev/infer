/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The suggestion for a copy made within one argument of a call while another
// argument, not sequenced before it, may read memory or call a function. Such
// an argument could run after a `std::move` and read the moved-from object, so
// only the `const &` remedy is offered. The test is syntactic and conservative:
// a sibling keeps the full advice only if it is built from constants and reads
// of named variables not declared as references. A read in an earlier
// statement, the function designator and the object of a member call (both
// evaluated first since C++17) keep it too. Each copy here is reported either
// way; only the wording changes.

namespace sibling_argument_messages {

struct Payload {
  int* p;
  long a, b, c, d, e, f, g, h;
  Payload();
  Payload(const Payload&);
  Payload(Payload&&);
  Payload& operator=(Payload&&);
  ~Payload();
};

struct External {
  int n;
};

struct Leaf {
  int n;
};

struct Inner {
  Leaf leaf;
};

struct Outer {
  Inner inner;
};

struct Holder {
  Payload payload;
  int n;
  External* ext;
  Outer outer;
  void (*callback)(Holder);
  int get() const { return n; }
  Holder();
  Holder(const Holder&);
  Holder(Holder&&);
  ~Holder();
};

struct Owner {
  Holder* q;
  Holder& operator*() const { return *q; }
  Holder* operator->() const { return q; }
  Owner();
  Owner(Owner&&);
  ~Owner();
};

struct Consumer {
  void consume(Holder v, int x);
  void consume_one(Holder v);
};

// reads the object through `q`, then clears `q`
struct Box {
  Holder* q;
  int read_then_clear() {
    int n = q->n;
    q = nullptr;
    return n;
  }
};

struct HolderLast {
  HolderLast(int x, Holder v);
};

struct HolderFirst {
  HolderFirst(Holder v, int x);
};

void consume_with_int(Holder v, int x);
void consume_int_first(int x, Holder v);
void consume_with_ref(Holder v, const int& x);
void consume_ints(int x, int y);
int copy_for_argument(Holder v);
int bump(int n) { return n + 1; }
int identity(int n) { return n; }
int ignore_holder(const Holder*) { return 7; }
bool check();
int check_and_return(int n);
Consumer& consumer_for(int n);

void sibling_reads_same_object_bad(Owner f) {
  Holder* raw = f.q;
  consume_with_int(*f, raw->n);
}

void sibling_reads_same_object_first_bad(Owner f) {
  Holder* raw = f.q;
  consume_int_first(raw->n, *f);
}

void sibling_reads_through_reference_bad(Owner f) {
  const int& n = f->n;
  consume_with_int(*f, n);
}

void sibling_reads_same_object_in_expression_bad(Owner f) {
  Holder* raw = f.q;
  consume_with_int(*f, raw->n + 1);
}

void sibling_calls_getter_on_same_object_bad(Owner f) {
  Holder* raw = f.q;
  consume_with_int(*f, raw->get());
}

void sibling_passes_field_to_function_bad(Owner f) {
  Holder* raw = f.q;
  consume_with_int(*f, bump(raw->n));
}

void sibling_reads_nested_subobject_bad(Owner f) {
  Holder* raw = f.q;
  consume_with_int(*f, raw->outer.inner.leaf.n);
}

void sibling_passes_reference_to_field_bad(Owner f) {
  Holder* raw = f.q;
  consume_with_ref(*f, raw->n);
}

void sibling_reads_in_ternary_condition_bad(Owner f) {
  Holder* raw = f.q;
  consume_with_int(*f, raw->n > 0 ? 7 : 9);
}

void sibling_reads_in_short_circuit_bad(Owner f) {
  Holder* raw = f.q;
  consume_with_int(*f, raw->n > 0 && check());
}

void sibling_reads_in_discarded_comma_operand_bad(Owner f) {
  Holder* raw = f.q;
  consume_with_int(*f, (check_and_return(raw->n), 0));
}

void sibling_stores_read_in_named_local_bad(Owner f) {
  Holder* raw = f.q;
  int n;
  consume_with_int(*f, (n = raw->n, n));
}

// the copy is nested in the first argument of the outer call
void copy_nested_in_argument_bad(Owner f) {
  Holder* raw = f.q;
  consume_ints(copy_for_argument(*f), raw->n);
}

// the read happens inside the call, which then drops the link it read through
void sibling_reads_through_cleared_link_bad(Owner f) {
  Box box{f.q};
  consume_with_int(*f, box.read_then_clear());
}

// a call may read, even when this one does not
void sibling_calls_nonreader_bad(Owner f) {
  Holder* raw = f.q;
  consume_with_int(*f, ignore_holder(raw));
}

void indirect_call_sibling_reads_same_object_bad(Owner f,
                                                 void (*fn)(Holder, int)) {
  Holder* raw = f.q;
  fn(*f, raw->n);
}

void member_pointer_call_sibling_reads_same_object_bad(
    Owner f, Consumer* obj, void (Consumer::*member)(Holder, int)) {
  Holder* raw = f.q;
  (obj->*member)(*f, raw->n);
}

// conservative: the read is of another object, but a dereference may read
// anything
void sibling_reads_other_object_bad(Owner f, Holder* other) {
  consume_with_int(*f, other->n);
}

void sibling_reads_through_saved_external_pointer_bad(Owner f) {
  External* external = f->ext;
  consume_with_int(*f, external->n);
}

void sibling_wraps_earlier_read_in_call_bad(Owner f) {
  int n = f->n;
  consume_with_int(*f, identity(n));
}

void parenthesized_constructor_reads_first_bad(Owner f) {
  Holder* raw = f.q;
  HolderLast p(raw->n, *f);
}

void braced_constructor_reads_last_bad(Owner f) {
  Holder* raw = f.q;
  HolderFirst p{*f, raw->n};
}

// LIMITATION: a braced list evaluates `raw->n` before copying `*f`, so moving
// would be safe, but the exported AST does not tell braces from parentheses
void braced_constructor_reads_first_bad(Owner f) {
  Holder* raw = f.q;
  HolderLast p{raw->n, *f};
}

// the full advice stays from here on

void read_sequenced_before_call_bad(Owner f) {
  int n = f->n;
  consume_with_int(*f, n);
}

void condition_read_sequenced_before_call_bad(Owner f) {
  int n = f->n > 0 ? 7 : 9;
  consume_with_int(*f, n);
}

void sibling_is_constant_bad(Owner f) { consume_with_int(*f, 7); }

void sibling_is_arithmetic_on_locals_bad(Owner f, int x) {
  int n = f->n;
  consume_with_int(*f, x > 0 ? n * 2 : -n);
}

// C++17 evaluates the function designator before the argument
void designator_read_before_argument_bad(Owner f) {
  Holder* raw = f.q;
  raw->callback(*f);
}

// C++17 evaluates the object of a member call before the argument
void object_read_before_argument_bad(Owner f) {
  Holder* raw = f.q;
  consumer_for(raw->n).consume_one(*f);
}

} // namespace sibling_argument_messages
