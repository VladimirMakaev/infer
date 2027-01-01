/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Every null dereference below is real. What this file records is the message. The null case of a
// model (a _Nullable return, a function on the nullable-return list, malloc failing) makes the
// result of a call equal to 0. Every zero of a path is one abstract value, the decompiler keeps one
// expression per value and looks it up by the value that represents the class, which can be an
// older zero. The null has to be named after the call once it is equal to 0, or the message names
// whichever older zero has an expression, or nothing at all.

#include <new>

extern "C" void* malloc(unsigned long size);

struct Sink {
  void take(int rate, bool flag) noexcept;
  int at(unsigned long i) const noexcept;
};

struct Source {
  Sink* _Nullable sink() const noexcept;
};

struct Handle {
  Source* source = nullptr;
};

void observe(int* p) noexcept;

// a bool formal that is false on the path
void bool_formal_bad(Handle* h, bool legacy) {
  if (!legacy && h->source != nullptr) {
    h->source->sink()->take(0, legacy);
  }
}

// a loop counter that is 0 on the first iteration
int loop_counter_bad(Handle* h, unsigned long n) {
  int total = 0;
  if (h->source == nullptr) {
    return 0;
  }
  for (unsigned long index = 0; index < n; ++index) {
    total += h->source->sink()->at(index);
  }
  return total;
}

struct Frame {
  Frame(int rate, bool flag);
  int rate;
  bool flag;
};

struct Consumer {
  void consume(const Frame& f) noexcept;
};

struct Producer {
  Consumer* _Nullable consumer() const noexcept;
};

// a constexpr bool read to build an object before the call
void constexpr_bool_bad(Producer* producer, int rate) {
  constexpr bool flag = false;
  Frame frame(rate, flag);
  if (producer != nullptr) {
    producer->consumer()->consume(frame);
  }
}

// an unrelated null pointer local
void unrelated_pointer_bad(Handle* h) {
  int* unused = nullptr;
  observe(unused);
  if (h->source != nullptr) {
    h->source->sink()->take(0, true);
  }
}

bool g_ready = false;

// a global bool that is false on the path
void global_bool_bad(Handle* h) {
  if (!g_ready && h->source != nullptr) {
    h->source->sink()->take(0, true);
  }
}

// the older zero is the constant stored into [muted], which has no expression
void constant_argument_bad(Handle* h, int rate) {
  constexpr bool muted = false;
  if (h->source != nullptr) {
    h->source->sink()->take(rate, muted);
  }
}

// a bool member that is false on the path
struct Widget {
  bool muted_ = false;
  Handle* h_ = nullptr;

  void bool_member_bad() {
    if (!muted_ && h_->source != nullptr) {
      h_->source->sink()->take(0, muted_);
    }
  }
};

// the null case of malloc
void malloc_bool_formal_bad(bool legacy) {
  if (!legacy) {
    static_cast<Sink*>(malloc(sizeof(Sink)))->take(0, legacy);
  }
}

void malloc_checked_ok(bool legacy) {
  if (!legacy) {
    if (Sink* s = static_cast<Sink*>(malloc(sizeof(Sink)))) {
      s->take(0, legacy);
    }
  }
}

// the null case of a function without a body on the nullable-return list
Sink* nullable_list_sink(int key) noexcept;

void nullable_list_bool_formal_bad(int key, bool legacy) {
  if (!legacy) {
    nullable_list_sink(key)->take(0, legacy);
  }
}

void nullable_list_checked_ok(int key, bool legacy) {
  if (!legacy) {
    if (Sink* s = nullable_list_sink(key)) {
      s->take(0, legacy);
    }
  }
}

Sink g_sink;

// the null case added to the summary of a function on the nullable-return list that is at the
// disjunct cap
Sink* nullable_list_capped(int a, int b, int c, int d, int e) {
  int n = 0;
  if (a) {
    n++;
  }
  if (b) {
    n++;
  }
  if (c) {
    n++;
  }
  if (d) {
    n++;
  }
  if (e) {
    n++;
  } // 2^5 paths, above the cap
  if (n == 0) {
    return nullptr;
  }
  return &g_sink;
}

void nullable_list_capped_bool_formal_bad(bool legacy) {
  if (!legacy) {
    nullable_list_capped(1, 1, 1, 1, 1)->take(0, legacy);
  }
}

// no other zero on the path
void nullable_call_named_bad(Handle* h) {
  if (h->source != nullptr) {
    h->source->sink()->take(1, true);
  }
}

// the null is held by a pointer local, and the message names it
void pointer_local_named_bad(Handle* h, bool legacy) {
  if (!legacy && h->source != nullptr) {
    Sink* s = h->source->sink();
    s->take(0, legacy);
  }
}

// a null pointer local read after the call is named after itself again
void null_local_read_after_call_bad(Handle* h) {
  int* p = nullptr;
  if (h->source != nullptr) {
    h->source->sink();
  }
  *p = 1;
}

struct Slot {
  Sink* sink;
};

// the null pointer is [slot], whatever the call returns
void null_slot_assigned_nullable_call_bad(Source* source) {
  Slot* slot = nullptr;
  slot->sink = source->sink();
}

bool coin() noexcept;

Sink* maybe_sink() {
  if (coin()) {
    return &g_sink;
  }
  return nullptr;
}

// a defined callee's null is named after the call too
void defined_callee_named_bad(bool legacy) {
  if (!legacy) {
    maybe_sink()->take(0, legacy);
  }
}

// the null pointer is [slot], whatever the defined callee returns
void null_slot_assigned_defined_call_bad() {
  Slot* slot = nullptr;
  slot->sink = maybe_sink();
}

void checked_ok(Handle* h, bool legacy) {
  if (!legacy && h->source != nullptr) {
    if (Sink* s = h->source->sink()) {
      s->take(0, legacy);
    }
  }
}

struct Sinks {
  Sink* _Nullable first() const noexcept;
  Sink* _Nullable second() const noexcept;
};

// the nulls of two different calls reaching one dereference stay two reports, each named after its
// own call
void two_nullable_calls_one_site_bad(Sinks* sinks, int key) {
  (key > 0 ? sinks->first() : sinks->second())->take(0, true);
}

int* _Nullable maybe_int(int token) noexcept;

// A message names the line its null comes from, not the column. When a line has two calls with the
// same name, their nulls keep the messages they had, whatever those name: named after the call, they
// would read the same, and reports that read the same at one place are one report. Each shape below
// keeps the number, the messages and the identities of its reports.

// two calls to the same function on one line: still two reports
int same_callee_two_calls_one_line_bad(bool key) {
  return *(key ? maybe_int(1) : maybe_int(2));
}

// the same on two lines: two reports, whose messages differ by their line
// clang-format off
int same_callee_two_lines_bad(bool key) {
  return *(key ? maybe_int(1)
               : maybe_int(2));
}
// clang-format on

// two calls to malloc on one line: still two reports
int malloc_two_calls_one_line_bad(bool key) {
  return *static_cast<int*>(key ? malloc(4) : malloc(8));
}

// three calls to malloc on one line
int three_mallocs_one_line_bad(int k) {
  return *static_cast<int*>(k == 0 ? malloc(4) : k == 1 ? malloc(8) : malloc(12));
}

// a literal null dereferenced first, then three calls to malloc on one line
int literal_then_three_mallocs_bad(int k) {
  int* p = nullptr;
  if (k == 0) {
    return *p;
  }
  return *static_cast<int*>(k == 1 ? malloc(8) : k == 2 ? malloc(12) : malloc(16));
}

// a literal null and two calls to malloc reaching one dereference, the literal first, then last
int literal_first_two_mallocs_bad(int k) {
  int* p = nullptr;
  if (k == 0) {
    return *p;
  }
  return *static_cast<int*>(k == 1 ? nullptr : k == 2 ? malloc(12) : malloc(16));
}

int literal_last_two_mallocs_bad(int k) {
  int* p = nullptr;
  if (k == 0) {
    return *p;
  }
  return *static_cast<int*>(k == 1 ? malloc(8) : k == 2 ? malloc(12) : nullptr);
}

// three calls to malloc in a template instantiated twice: the instances report alike
template <int N>
static int three_mallocs_template(int k) {
  return *static_cast<int*>(k == N ? malloc(4) : k == N + 1 ? malloc(8) : malloc(12));
}

int three_mallocs_template_zero_bad(int k) { return three_mallocs_template<0>(k); }

int three_mallocs_template_five_bad(int k) { return three_mallocs_template<5>(k); }

// The null cases of checked or discarded calls do not change the report of a literal null.

int literal_after_checked_nullable_calls_bad(int k) {
  if (k > 0) {
    if (maybe_int(1) != nullptr) {
      return 0;
    }
  } else if (maybe_int(2) != nullptr) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int literal_after_discarded_mallocs_bad() {
  observe(static_cast<int*>(malloc(1)));
  observe(static_cast<int*>(malloc(2)));
  int* z = nullptr;
  return *z;
}

struct Counter {
  int n;
};

// new (std::nothrow) goes through a builtin, whose name is no name for a reader
int nothrow_new_bad() { return (new (std::nothrow) Counter())->n; }

int* _Nullable later_int() noexcept;

void take_first(int* _Nonnull first, int* second) noexcept;

// the null passed first is named after its own call, whether or not the second call returns null
void null_argument_named_after_its_call_bad() { take_first(maybe_int(1), later_int()); }

// Last, as #line renumbers the rest of the file: two dereferences at one place, each reached by the
// null of a different call of the same function on that line. The messages they had keep them two
// reports, each with the identity it had.
// clang-format off
int same_place_two_calls_bad(int k, bool gate) {
  if (k > 0) {
    if (gate) {
      return 0;
    }
#line 1001
  return *    maybe_int(1);
  }
#line 1001
  return *maybe_int(2);
}
// clang-format on
