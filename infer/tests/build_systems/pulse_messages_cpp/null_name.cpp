/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Every zero of a path is one abstract value, so a member that holds false and a null pointer
// member share it. The message has to name the pointer that is dereferenced, not the other one.

struct Holder {
  bool flag_{false};
  int* ptr_{nullptr};

  int get() {
    if (flag_) {
      return 0;
    }
    return *ptr_;
  }
};

int zero_member_shares_the_value_bad() {
  Holder h;
  return h.get();
}

// the dereference is in the same function, where the value's origin already names it
int same_function_bad() {
  Holder h;
  return *h.ptr_;
}

// no second zero to confuse it with
struct OnlyPointer {
  int* ptr_{nullptr};

  int get() { return *ptr_; }
};

int only_pointer_bad() {
  OnlyPointer h;
  return h.get();
}

// the callee dereferences a pointer it was handed, so there is no member to name
int deref_param(int* q) { return *q; }

int null_argument_bad() { return deref_param(nullptr); }

// A local or formal that holds 0 shares the value too, but a variable of integer type is never
// the pointer. Here the null is the one malloc may return, dereferenced without a variable.

extern "C" void* malloc(unsigned long size);
extern "C" void free(void* ptr);

struct Cell {
  int rate_;
  bool flag_;

  Cell* mark(bool flag) {
    flag_ = flag;
    return this;
  }

  Cell* put(unsigned long i) {
    rate_ = static_cast<int>(i);
    return this;
  }
};

void bool_parameter_is_not_the_pointer_bad(bool legacy) {
  if (!legacy) {
    free(static_cast<Cell*>(malloc(sizeof(Cell)))->mark(legacy));
  }
}

void loop_counter_is_not_the_pointer_bad(unsigned long n) {
  for (unsigned long index = 0; index < n; ++index) {
    free(static_cast<Cell*>(malloc(sizeof(Cell)))->put(index));
  }
}

struct Frame {
  Frame(int rate, bool flag) : rate(rate), flag(flag) {}
  int rate;
  bool flag;
};

struct Consumer {
  int rate_;

  Consumer* consume(const Frame& f) {
    rate_ = f.rate;
    return this;
  }
};

void local_bool_is_not_the_pointer_bad() {
  constexpr bool flag = false;
  Frame frame(1, flag);
  free(static_cast<Consumer*>(malloc(sizeof(Consumer)))->consume(frame));
}

// a pointer local that holds the null is the right name
void pointer_local_is_named_bad(bool legacy) {
  if (!legacy) {
    Cell* cell = static_cast<Cell*>(malloc(sizeof(Cell)));
    free(cell->mark(legacy));
  }
}

// and so is the call that returned it
Cell* raw_cell() { return static_cast<Cell*>(malloc(sizeof(Cell))); }

void call_is_named_bad(bool legacy) {
  if (!legacy) {
    free(raw_cell()->mark(legacy));
  }
}

void checked_allocation_ok(bool legacy) {
  if (!legacy) {
    if (Cell* cell = static_cast<Cell*>(malloc(sizeof(Cell)))) {
      free(cell->mark(legacy));
    }
  }
}

// Two nulls of different origins reach one dereference. Neither is held by a pointer variable, so
// both messages read the same, yet each stays a report of its own.
void either_allocation_bad(bool small) {
  free(static_cast<Cell*>(small ? malloc(sizeof(Cell)) : malloc(2 * sizeof(Cell)))->mark(small));
}

void allocation_or_null_bad(bool flag) {
  free(static_cast<Cell*>(flag ? malloc(sizeof(Cell)) : nullptr)->mark(flag));
}
