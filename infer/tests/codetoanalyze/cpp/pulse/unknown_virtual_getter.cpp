/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A getter that Pulse cannot resolve: a virtual method with no body, called on
// a receiver it may modify. Every call gets a fresh result, so testing one call
// tells Pulse nothing about the next one.
namespace unknown_virtual_getter {

struct Data {
  int v;
};

struct Item {
  Data data;
  Data* ptr;
};

// Contract: item() is a side-effect-free lookup. It changes nothing, and it
// returns null or a live Item, the same result at every call while the source
// is unchanged (reset() or code that may modify the source changes it). Writing
// to the returned item does not change which item it returns.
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

  // the caller tested the same getter on the same receiver; only that
  // side-effect-free call runs before the second one, so neither source_ nor
  // the source can have changed and by the contract the second call returns the
  // same live item; it gets a fresh result in Pulse, so the null branch is
  // reported

  int FP_guarded_same_call_ok() {
    if (source_->item()) {
      return data()->v;
    }
    return 0;
  }

  int FP_early_return_same_call_ok() {
    if (!source_->item()) {
      return 0;
    }
    return data()->v;
  }

  int FP_intra_same_call_ok() {
    if (source_->item()) {
      Item* it = source_->item();
      if (it == nullptr) {
        int* p = nullptr;
        return *p;
      }
    }
    return 0;
  }

  // the null result of data() is reported when nothing ties it to a test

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

  // writing to the item changes neither source_ nor which item the source
  // returns, so by the contract the second call returns the same item, whose
  // field was just cleared; Pulse gives the second call a fresh result and
  // misses the null field
  int FN_cleared_through_first_result_bad() {
    if (Item* it = source_->item()) {
      it->ptr = nullptr;
      return source_->item()->ptr->v;
    }
    return 0;
  }
};

// known writes between the test and the second call can change the result

// no contract: item() may depend on ready and on globals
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

// no contract: peek() may return slot->value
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

// a store to a field of the receiver can change the result too (no contract:
// current() may depend on pos)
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

// the arguments in ... are inputs too (no contract: find() may look at all of
// its arguments)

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

// a method that consumes what it returns (no contract)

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
int pop_then_take_bad(Queue* q) {
  if (q->pop()) {
    return take(q)->v;
  }
  return 0;
}

// the test consumed the only element and the second result is dereferenced
// without a test: a fresh result of an unknown call is not known to be null
int FN_pop_twice_direct_bad(Queue* q) {
  if (q->pop()) {
    return q->pop()->v;
  }
  return 0;
}

// the loop can be left after several elements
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

// two results of a factory are two objects
// Contract: create() returns null or a distinct object allocated with new,
// which the caller owns and may delete.
struct Factory {
  virtual Data* create() = 0;
};

void create_twice_delete_ok(Factory* factory) {
  Data* a = factory->create();
  Data* b = factory->create();
  delete a;
  delete b;
}

} // namespace unknown_virtual_getter
