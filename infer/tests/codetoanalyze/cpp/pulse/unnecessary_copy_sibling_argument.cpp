/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Advising `std::move` on an argument whose sibling may read the same object.
//
// Parameter initialisations are indeterminately sequenced since C++17, so in
// `callee(std::move(*p), raw->n)` with `raw` and `p` the same pointer, the
// sibling may read the object before or after the move. The copy is still
// unnecessary, so the report stays; only the suggestion drops its `std::move`
// half whenever another argument may read memory or call a function.
//
// The reports themselves are unchanged by that, which is why the expectations
// here are the same before and after: the suggestion text is not one of the
// fields the test expectations compare. These arms pin WHICH functions report;
// the wording is compared in build_systems/pulse_messages_cpp.

namespace sibling_argument {

// A pointer field keeps the type out of the cheap-to-copy escape, and the move
// operations are what make `std::move` advice possible at all: without them
// the suggestion says the type has no move operations instead.
struct Payload {
  int* p;
  long a, b, c, d, e, f, g, h;
  Payload();
  Payload(const Payload&);
  Payload(Payload&&);
  Payload& operator=(Payload&&);
  ~Payload();
};

struct Holder {
  Payload payload;
  int n;
  int get() const { return n; }
  Holder();
  Holder(const Holder&);
  Holder(Holder&&);
  ~Holder();
};

// An owning handle whose dereference operators are visible to the analysis.
struct Owner {
  Holder* q;
  Holder& operator*() const { return *q; }
  Holder* operator->() const { return q; }
  Owner();
  Owner(Owner&&);
  ~Owner();
};

void consume(Holder v);
void consume_with_int(Holder v, int x);
void consume_with_ptr(Holder v, Holder* p);

// A sibling argument reads the copied object through a second pointer to it.
// That read and a move of the copy would be indeterminately sequenced.
void sibling_reads_same_object_bad(Owner f) {
  Holder* raw = f.q;
  consume_with_int(*f, raw->n);
}

// The same through a reference rather than a pointer.
void sibling_reads_same_object_via_ref_bad(Owner f) {
  Holder& r = *f;
  consume_with_int(*f, r.n);
}

// The sibling argument is itself a pointer to the copied object. This one is
// already silent: a pointer-typed argument is compared against the copy's
// source directly, and the whole report is dropped rather than its advice.
void sibling_is_pointer_to_same_object_ok(Owner f) {
  Holder* raw = f.q;
  consume_with_ptr(*f, raw);
}

// The sibling reads a different object. Moving would be safe, but a
// dereference may read anything, so the suggestion leaves `std::move` out.
void sibling_reads_other_object_bad(Owner f, Holder* other) {
  consume_with_int(*f, other->n);
}

// No sibling at all: nothing can observe the moved-from object.
void no_sibling_bad(Owner f) { consume(*f); }

// The read is sequenced before the call by its own statement, so the move is
// safe and the advice is unchanged.
void read_sequenced_before_call_bad(Owner f) {
  int n = f->n;
  consume_with_int(*f, n);
}

} // namespace sibling_argument
