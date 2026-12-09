/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A getter that Pulse cannot resolve: a virtual method with no body, called on a
// receiver it may modify. Two calls may be assumed to agree on the nullness of
// their results only while nothing they could depend on may have changed.
namespace unknown_virtual_getter {

struct Data {
  int v;
};

struct Item {
  Data data;
  Data* ptr;
};

struct Source {
  virtual Item* item() = 0;
  virtual Item* other_item() = 0;
  virtual void reset() = 0;
};

void consume(Source* source);

struct Holder {
  Source* source_;
  Source* other_source_;
  Data* spare_;

  // returns null only when source_->item() does
  Data* data() {
    if (Item* it = source_->item()) {
      return &it->data;
    }
    return nullptr;
  }

  // also returns null when the item's field is null
  Data* field() {
    if (Item* it = source_->item()) {
      if (it->ptr) {
        return it->ptr;
      }
    }
    return nullptr;
  }

  // the caller already tested the same getter on the same receiver

  int guarded_same_call_ok() {
    if (source_->item()) {
      return data()->v;
    }
    return 0;
  }

  int early_return_same_call_ok() {
    if (!source_->item()) {
      return 0;
    }
    return data()->v;
  }

  int intra_same_call_ok() {
    if (source_->item()) {
      Item* it = source_->item();
      if (it == nullptr) {
        int* p = nullptr;
        return *p;
      }
    }
    return 0;
  }

  // the null result of data() is still reported when nothing ties it to a test

  int unguarded_bad() { return data()->v; }

  int guarded_other_call_bad() {
    if (source_->other_item()) {
      return data()->v;
    }
    return 0;
  }

  int guarded_other_receiver_bad() {
    if (other_source_->item()) {
      return data()->v;
    }
    return 0;
  }

  int guarded_then_reassign_bad(Source* source) {
    if (source_->item()) {
      source_ = source;
      return data()->v;
    }
    return 0;
  }

  int guarded_then_reset_bad() {
    if (source_->item()) {
      source_->reset();
      return data()->v;
    }
    return 0;
  }

  int guarded_then_escape_bad() {
    if (source_->item()) {
      consume(source_);
      return data()->v;
    }
    return 0;
  }

  // a non-null item may still have a null field
  int guarded_null_field_bad() {
    if (source_->item()) {
      return field()->v;
    }
    return 0;
  }

  // the non-null path of a callee does not make what follows latent
  void touch() {
    if (Item* it = source_->item()) {
      it->ptr = spare_;
    }
  }

  int guarded_then_touch_then_null_bad() {
    if (source_->item()) {
      touch();
      int* p = nullptr;
      return *p;
    }
    return 0;
  }

  // only nullness is shared: the second call may return another object, so the
  // field cleared through the first one is not known to be null (as before)
  int FN_cleared_through_first_result_bad() {
    if (Item* it = source_->item()) {
      it->ptr = nullptr;
      return source_->item()->ptr->v;
    }
    return 0;
  }
};

// known writes between the test and the second call

struct Switch {
  virtual Item* item() = 0;
  int ready;
};

Data* switch_data(Switch* s) {
  if (Item* it = s->item()) {
    return &it->data;
  }
  return nullptr;
}

void disable(Switch* alias) { alias->ready = 0; }

int known_setter_via_alias_bad(Switch* s) {
  if (s->item()) {
    Switch* alias = s;
    disable(alias);
    return switch_data(s)->v;
  }
  return 0;
}

int known_setter_on_one_branch_bad(Switch* s, bool change) {
  if (s->item()) {
    if (change) {
      disable(s);
    }
    return switch_data(s)->v;
  }
  return 0;
}

struct Slot {
  Item* value;
};

struct Indirect {
  virtual Item* peek() = 0;
  Slot* slot;
};

Data* indirect_data(Indirect* s) {
  if (Item* it = s->peek()) {
    return &it->data;
  }
  return nullptr;
}

void clear_slot(Slot* slot) { slot->value = nullptr; }

int known_write_to_reachable_state_bad(Indirect* s) {
  Slot* alias = s->slot;
  if (s->peek()) {
    clear_slot(alias);
    return indirect_data(s)->v;
  }
  return 0;
}

bool enabled = true;

void disable_global() { enabled = false; }

int known_write_to_global_bad(Switch* s) {
  if (s->item()) {
    disable_global();
    return switch_data(s)->v;
  }
  return 0;
}

// the arguments in ... are inputs too

struct Table {
  virtual Item* find(int table, ...) = 0;
};

Data* find_zero(Table* t) {
  if (Item* it = t->find(0, 0)) {
    return &it->data;
  }
  return nullptr;
}

int different_variadic_argument_bad(Table* t) {
  if (t->find(0, 1)) {
    return find_zero(t)->v;
  }
  return 0;
}

int different_variadic_argument_intra_bad(Table* t) {
  if (t->find(0, 1) && !t->find(0, 0)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// two results of a factory are still two objects
struct Factory {
  virtual Data* create() = 0;
};

void create_twice_delete_ok(Factory* factory) {
  Data* a = factory->create();
  Data* b = factory->create();
  delete a;
  delete b;
}

// a method that consumes what it returns

struct Queue {
  virtual Data* pop() = 0;
};

Data* take(Queue* q) {
  if (Data* d = q->pop()) {
    return d;
  }
  return nullptr;
}

// the test in the caller consumed the only element, take() gets null
int FN_pop_then_take_bad(Queue* q) {
  if (q->pop()) {
    return take(q)->v;
  }
  return 0;
}

// the loop can still be left after several elements
int pop_loop_twice_bad(Queue* q) {
  int n = 0;
  while (q->pop()) {
    n++;
  }
  if (n > 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// any store the getter may see may change what it returns
struct Cursor {
  virtual Item* current() = 0;
  int pos;
};

Data* current_data(Cursor* c) {
  if (Item* it = c->current()) {
    return &it->data;
  }
  return nullptr;
}

int guarded_then_store_bad(Cursor* c) {
  if (c->current()) {
    c->pos++;
    return current_data(c)->v;
  }
  return 0;
}

// a local whose address never escapes is out of the getter's reach
int guarded_then_local_store_ok(Switch* s) {
  int n = 0;
  if (s->item()) {
    n = 1;
    return switch_data(s)->v + n;
  }
  return n;
}

// a pointer argument is an input through what it points to, which a store to a
// local may change: such calls are not tied
struct Keyed {
  virtual Item* find(const unsigned char* key) = 0;
};

int direct_const_pointee_store_bad(Keyed* source) {
  unsigned char key = 1;
  if (source->find(&key)) {
    key = 0;
    if (!source->find(&key)) {
      int* p = nullptr;
      return *p;
    }
  }
  return 0;
}

// a local whose address escaped may be read by a getter with no argument
unsigned char* published;

void publish(unsigned char* key) { published = key; }

int escaped_local_store_bad(Source* source) {
  unsigned char alive = 1;
  publish(&alive);
  if (source->item()) {
    unsigned char* alias = &alive;
    *alias = 0;
    if (!source->item()) {
      published = nullptr;
      int* p = nullptr;
      return *p;
    }
  }
  published = nullptr;
  return 0;
}

// a write done by a model
unsigned char flag = 1;

int guarded_then_modeled_write_bad(Switch* s) {
  if (s->item()) {
    __builtin_memset(&flag, 0, 1);
    return switch_data(s)->v;
  }
  return 0;
}

// closing a descriptor changes what a getter that queries it returns, also
// through a callee
extern "C" int close(int fd);

struct Descriptors {
  virtual Item* item(int fd) = 0;
};

void close_descriptor(int fd) { close(fd); }

int close_direct_bad(Descriptors* d, int fd) {
  if (d->item(fd)) {
    close(fd);
    if (!d->item(fd)) {
      int* p = nullptr;
      return *p;
    }
  }
  return 0;
}

int close_through_summary_bad(Descriptors* d, int fd) {
  if (d->item(fd)) {
    close_descriptor(fd);
    if (!d->item(fd)) {
      int* p = nullptr;
      return *p;
    }
  }
  return 0;
}

// a scalar argument passed by value is part of what ties two calls
int same_descriptor_ok(Descriptors* d, int fd) {
  if (d->item(fd) && !d->item(fd)) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// what the callee does before its own call counts too, unless it stays in its
// stack frame

Data* disable_then_data(Switch* s) {
  disable(s);
  return switch_data(s);
}

int guarded_callee_writes_first_bad(Switch* s) {
  if (s->item()) {
    return disable_then_data(s)->v;
  }
  return 0;
}

Data* count_then_data(Switch* s, int n) {
  int local = n;
  local++;
  if (local > n) {
    return switch_data(s);
  }
  return nullptr;
}

int guarded_callee_local_work_ok(Switch* s, int n) {
  if (s->item() && n < 100) {
    return count_then_data(s, n)->v;
  }
  return 0;
}

// each iteration of a loop may see another answer, from its first one on
int FP_guarded_then_loop_ok(Switch* s, int n) {
  int sum = 0;
  if (s->item()) {
    for (int i = 0; i < n; i++) {
      sum += switch_data(s)->v;
    }
  }
  return sum;
}

// non-virtual unknown methods are not memoized
struct Plain {
  Item* item();
};

Data* plain_data(Plain* p) {
  if (Item* it = p->item()) {
    return &it->data;
  }
  return nullptr;
}

int FP_plain_guarded_same_call_ok(Plain* p) {
  if (p->item()) {
    return plain_data(p)->v;
  }
  return 0;
}

} // namespace unknown_virtual_getter
