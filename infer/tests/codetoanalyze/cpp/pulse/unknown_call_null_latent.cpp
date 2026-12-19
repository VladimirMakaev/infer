/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <array>
#include <cstdlib>
#include <exception>
#include <memory>

// A null decided by the value of an unknown call that takes caller values, or by a value read
// from such a result, in a callee, is latent: callers choose the inputs.
namespace unknown_call_null_latent {

struct Obj {
  int f = 0;
};

Obj g_obj;
int g_count;

// ---- values read from the result of an unknown call: a span over a control

template <class T>
class Span {
 public:
  Span(T* ptr, int count) : data_(ptr), size_(count) {
    if (!(ptr || count == 0)) {
      std::terminate();
    }
  }
  T* data() const { return data_; }

 private:
  T* data_;
  int size_;
};

struct Layout {
  int element_size;
};

struct Control {
  unsigned flags_{0};
  unsigned count_{1};
  int* data_{nullptr};
  const Layout* layout_{nullptr};

  bool is_dirty() const { return (flags_ & 1u) != 0; }
  int total_size() const {
    if (layout_ == nullptr) {
      return 0;
    }
    return count_ * 4;
  }
  Span<int> get_span() const { return Span<int>(data_, total_size() / 4); }
};

// std::array::operator[] is not translated: an unknown call that may write through [this]
struct ArrayWrapper {
  Control& operator[](int i) { return controls_[i]; }
  std::array<Control, 4> controls_;
};

struct SpanArrayComp {
  ArrayWrapper params_;
  int span_data_via_array_wrapper_latent_ok() {
    if (params_[1].is_dirty()) {
      int* src = params_[1].get_span().data();
      return src[0];
    }
    return 0;
  }
};

struct Storage {
  Control& at(int i);
};

struct StorageWrapper {
  Storage s_;
  Control& operator[](int i) { return s_.at(i); }
};

struct SpanStorageComp {
  StorageWrapper params_;
  int span_data_via_unknown_accessor_latent_ok() {
    if (params_[1].is_dirty()) {
      int* src = params_[1].get_span().data();
      return src[0];
    }
    return 0;
  }
};

// ---- a getter sets an error on each null return; the error type is defined elsewhere

struct Error {
  static Error make(int code);
  explicit operator bool() const;
  int code = 0;
};

Obj* lookup(int id);
Obj* lookup0();

Obj* get_device(Error& error, int id) {
  error = Error{};
  Obj* d = lookup(id);
  if (d == nullptr) {
    error = Error::make(1);
    return nullptr;
  }
  return d;
}

int deref_after_unknown_error_check_latent_ok(Error& error, int id) {
  Obj* d = get_device(error, id);
  if (error) {
    return 0;
  }
  return d->f;
}

// ---- an unrelated earlier test pins another value to the same constant

int unknown_d(int x);
bool has_d(int x) { return unknown_d(x) != 0; }

int arg_answer_after_test_latent_ok(int x, Obj* q) {
  if (q == nullptr) {
    g_count++;
  }
  Obj* p = nullptr;
  if (has_d(x)) {
    p = &g_obj;
  }
  return p->f;
}

int unknown_u1(int x);
int unknown_u2(int x);
bool has_either(int x) { return unknown_u1(x) != 0 || unknown_u2(x) != 0; }

int two_applications_after_test_latent_ok(int x, Obj* q) {
  if (q == nullptr) {
    g_count++;
  }
  Obj* p = nullptr;
  if (has_either(x)) {
    p = &g_obj;
  }
  return p->f;
}

// ---- reported

int unknown_g(int x);

int unknown_answer_same_procedure_bad(int x) {
  Obj* p = nullptr;
  if (unknown_g(x) != 0) {
    p = &g_obj;
  }
  return p->f;
}

int unknown_h(int x);

int unknown_answer_same_procedure_after_test_bad(int x, Obj* q) {
  if (q == nullptr) {
    g_count++;
  }
  Obj* p = nullptr;
  if (unknown_h(x) != 0) {
    p = &g_obj;
  }
  return p->f;
}

int known_model_null_bad() {
  std::unique_ptr<Obj> p;
  return p->f;
}

Obj* get_ground(Error& error) {
  error = Error{};
  Obj* d = lookup0();
  if (d == nullptr) {
    return nullptr;
  }
  return d;
}

int ground_unknown_null_bad() {
  Error error;
  return get_ground(error)->f;
}

int unknown_k(int x);
bool has_const() { return unknown_k(42) != 0; }

int constant_arg_answer_bad() {
  Obj* p = nullptr;
  if (has_const()) {
    p = &g_obj;
  }
  return p->f;
}

Obj* pick(bool use_null) {
  if (use_null) {
    return nullptr;
  }
  return &g_obj;
}

int forced_known_null_bad() { return pick(true)->f; }

// the test of the result of an unknown call that may write through its argument is not kept
struct Ctx {
  int poll();
};

bool ready(Ctx& c) { return c.poll() != 0; }

int null_after_impure_branching_callee_bad(Ctx& c) {
  if (ready(c)) {
    g_count++;
  }
  Obj* p = nullptr;
  return p->f;
}

struct Registry {
  int has(int id);
};

bool registered(Registry& r, int id) { return r.has(id) != 0; }

int impure_answer_bad(Registry& r, int id) {
  Obj* p = nullptr;
  if (registered(r, id)) {
    p = &g_obj;
  }
  return p->f;
}

// the caller pins the unknown call's argument after the call: the condition is about u(0)
int unknown_a0(int x);
bool has_a0(int x) { return unknown_a0(x) != 0; }

int argument_pinned_after_call_bad(int x) {
  Obj* p = nullptr;
  if (has_a0(x)) {
    p = &g_obj;
  }
  if (x == 0) {
    g_count++;
  }
  return p->f;
}

int unknown_a7(int x);
bool has_a7(int x) { return unknown_a7(x) != 0; }

int argument_pinned_to_seven_after_call_bad(int x) {
  Obj* p = nullptr;
  if (has_a7(x)) {
    p = &g_obj;
  }
  if (x == 7) {
    g_count++;
  }
  return p->f;
}

struct Handle {
  int id;
};

int unknown_ah(Handle* h);
bool has_ah(Handle* h) { return unknown_ah(h) != 0; }

int pointer_argument_null_after_call_bad(Handle* h) {
  Obj* p = nullptr;
  if (has_ah(h)) {
    p = &g_obj;
  }
  if (h == nullptr) {
    g_count++;
  }
  return p->f;
}

int unknown_a2(int x);
bool inner_a2(int x) { return unknown_a2(x) != 0; }
bool has_a2(int x) { return inner_a2(x); }

int argument_pinned_after_two_summaries_bad(int x) {
  Obj* p = nullptr;
  if (has_a2(x)) {
    p = &g_obj;
  }
  if (x == 0) {
    g_count++;
  }
  return p->f;
}

int unknown_ab(int x);
bool has_ab(int x) { return unknown_ab(x) != 0; }

int deref_in_argument_branch_after_call_bad(int x) {
  Obj* p = nullptr;
  if (has_ab(x)) {
    p = &g_obj;
  }
  if (x == 0) {
    return p->f;
  }
  return 0;
}

int unknown_bb(int x);
bool has_bb(int x) { return unknown_bb(x) != 0; }

int deref_in_argument_branch_before_call_bad(int x) {
  if (x == 0) {
    Obj* p = nullptr;
    if (has_bb(x)) {
      p = &g_obj;
    }
    return p->f;
  }
  return 0;
}

// a value stored into the result of an unknown call was not read from it
struct Counter {
  int count;
};

struct Board {
  Counter& counter();
  Counter* counter_ptr();
};

int independent_coin();

bool stored_answer(Board& b) {
  int n = independent_coin();
  bool answer = n != 0;
  b.counter().count = n;
  return answer;
}

int stored_answer_bad(Board& b) {
  Obj* p = nullptr;
  if (stored_answer(b)) {
    p = &g_obj;
  }
  return p->f;
}

int other_coin();

bool stored_then_read_back(Board& b) {
  Counter* c = b.counter_ptr();
  if (c == nullptr) {
    return true;
  }
  c->count = other_coin();
  return c->count != 0;
}

int stored_then_read_back_bad(Board& b) {
  Obj* p = nullptr;
  if (stored_then_read_back(b)) {
    p = &g_obj;
  }
  return p->f;
}

// the unknown call does not take caller values: what it returns is not chosen by callers
struct Poller {
  Counter* counter();
};

bool polled(Poller& p) { return p.counter()->count != 0; }

int local_poller_two_reads_bad() {
  Poller poller;
  if (!polled(poller)) {
    return 0;
  }
  if (polled(poller)) {
    return 0;
  }
  Obj* p = nullptr;
  return p->f;
}

// the caller pins the argument through arithmetic after the call (latent before: the call's value
// was not seen as ground)
int unknown_p2(int x);
bool has_p2(int x) { return unknown_p2(x) != 0; }

int argument_pinned_by_arithmetic_after_call_bad(int x) {
  Obj* p = nullptr;
  if (has_p2(x)) {
    p = &g_obj;
  }
  if (x + 1 == 1) {
    return p->f;
  }
  return 0;
}

// the caller pins the argument to a string literal after the call
int route_for_string(const char* mode);
bool has_string_route(const char* mode) { return route_for_string(mode) != 0; }

int argument_pinned_to_literal_after_call_bad(const char* mode) {
  const char* fixed = "literal";
  Obj* p = nullptr;
  if (has_string_route(mode)) {
    p = &g_obj;
  }
  if (mode == fixed) {
    return p->f;
  }
  return 0;
}

int route_for_literal(const char* mode);
bool has_literal_route(const char* mode) { return route_for_literal(mode) != 0; }

int string_literal_argument_bad() {
  Obj* p = nullptr;
  if (has_literal_route("literal")) {
    p = &g_obj;
  }
  return p->f;
}

// a value read from an unknown result over an object fixed to a static address
struct Gauge {
  int value;
};

struct Meter {
  Gauge& get();
};

bool meter_poll(Meter& m) { return m.get().value != 0; }

int poll_on_static_meter_after_call_bad(Meter* in) {
  Obj* p = nullptr;
  if (in && meter_poll(*in)) {
    p = &g_obj;
  }
  static Meter concrete;
  if (in == &concrete) {
    return p->f;
  }
  return 0;
}

// unrelated invalid accesses after a test that callers cannot influence
int use_after_free_after_local_poll_bad() {
  int* buf = static_cast<int*>(std::malloc(sizeof(int)));
  if (buf == nullptr) {
    return 0;
  }
  std::free(buf);
  Meter m;
  if (meter_poll(m)) {
    g_count++;
  }
  return *buf;
}

void double_free_after_local_poll_bad() {
  int* buf = static_cast<int*>(std::malloc(sizeof(int)));
  if (buf == nullptr) {
    return;
  }
  std::free(buf);
  Meter m;
  if (meter_poll(m)) {
    g_count++;
  }
  std::free(buf);
}

// ---- latent

// two unknown results compared equal before the test of one of them
int equal_left(int x);
int equal_right(int x);

bool both_equal_and_zero(int x) {
  int left = equal_left(x);
  int right = equal_right(x);
  if (left != right) {
    return false;
  }
  return right == 0;
}

int equal_applications_after_test_latent_ok(int x, Obj* q) {
  if (q == nullptr) {
    g_count++;
  }
  Obj* p = nullptr;
  if (!both_equal_and_zero(x)) {
    p = &g_obj;
  }
  return p->f;
}

int unknown_b(int x);
bool has_b(int x) { return unknown_b(x) != 0; }

int pure_answer_latent_ok(int x) {
  Obj* p = nullptr;
  if (has_b(x)) {
    p = &g_obj;
  }
  return p->f;
}

// ---- false negatives

// The null does not depend on the callee's test, but each path carries one outcome of it, and
// that outcome depends on [x], so every path is latent.
// Revisit: decide latency across paths that differ only in the outcome of one condition.
int unknown_c(int x);
bool answer_c(int x) { return unknown_c(x) != 0; }

int FN_null_after_pure_branching_callee_bad(int x) {
  if (answer_c(x)) {
    g_count++;
  }
  Obj* p = nullptr;
  return p->f;
}

// Same, for a callee that tests a value read from an unknown result.
// Revisit: decide latency across paths that differ only in the outcome of one condition.
struct State {
  int count;
};

struct Session {
  State* state();
};

bool session_ok(Session& s) { return s.state()->count != 0; }

int FN_null_after_callee_tests_unknown_result_field_bad(Session& s) {
  if (session_ok(s)) {
    g_count++;
  }
  Obj* p = nullptr;
  return p->f;
}

// Same, for two reads: each call may read a different value, so the path stays feasible.
// Revisit: decide latency across paths that differ only in the outcome of one condition.
int FN_two_reads_of_unknown_result_field_bad(Session& s) {
  if (!session_ok(s)) {
    return 0;
  }
  if (session_ok(s)) {
    return 0;
  }
  Obj* p = nullptr;
  return p->f;
}

// Same through a wrapper that reads twice: each read keeps its own identity.
// Revisit: decide latency across paths that differ only in the outcome of one condition.
bool read_twice(Session& s) {
  if (!session_ok(s)) {
    return false;
  }
  return !session_ok(s);
}

int FN_two_reads_through_wrapper_bad(Session& s) {
  if (read_twice(s)) {
    Obj* p = nullptr;
    return p->f;
  }
  return 0;
}

// Same for invalid accesses of other kinds after such a callee.
// Revisit: decide latency across paths that differ only in the outcome of one condition.
int FN_use_after_free_after_poll_bad(Meter& m) {
  int* buf = static_cast<int*>(std::malloc(sizeof(int)));
  if (buf == nullptr) {
    return 0;
  }
  std::free(buf);
  if (meter_poll(m)) {
    g_count++;
  }
  return *buf;
}

// Revisit: decide latency across paths that differ only in the outcome of one condition.
void FN_double_free_after_poll_bad(Meter& m) {
  int* buf = static_cast<int*>(std::malloc(sizeof(int)));
  if (buf == nullptr) {
    return;
  }
  std::free(buf);
  if (meter_poll(m)) {
    g_count++;
  }
  std::free(buf);
}

// the caller tests the value itself: reported
int session_count(Session& s) { return s.state()->count; }

int null_after_caller_tests_unknown_result_field_bad(Session& s) {
  if (session_count(s) != 0) {
    g_count++;
  }
  Obj* p = nullptr;
  return p->f;
}

// Same, after an unrelated test of [q]: reported only because both values were equal to 0.
// Revisit: decide latency across paths that differ only in the outcome of one condition.
int unknown_e(int x);
bool answer_e(int x) { return unknown_e(x) != 0; }

int FN_counter_answer_after_test_bad(int x, Obj* q) {
  if (q != nullptr) {
    return q->f;
  }
  if (answer_e(x)) {
    g_count++;
  }
  Obj* p = nullptr;
  return p->f;
}

} // namespace unknown_call_null_latent
