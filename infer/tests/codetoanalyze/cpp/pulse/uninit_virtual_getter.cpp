/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A local that receives the result of a trivial virtual getter, called through a pointer member
// whose dynamic type is unknown, is initialized by that store: the call either applies the
// getter's summary or, when it stays unresolved, returns a fresh value. When the getter returns
// the address of an initialized member, the fields read through the local are initialized too.
// None of these reads is reported, whatever the dispatch, the receiver or the declaration around
// the call. Each client class is also used by a caller below it that gives it valid receivers.
// The _bad controls show that a getter returning an uninitialized member, a local left unset on a
// path and an unfilled aggregate are reported.

extern "C" void* malloc(decltype(sizeof(0)) size);
extern "C" void free(void* ptr);
void* operator new(decltype(sizeof(0)) size, void* where) noexcept;

namespace uninit_virtual_getter {

struct Slot {
  int state;
  int value;
};

// How the call is resolved. Each group has its own classes, so an override that makes the calls
// of one group unknown does not change how the calls of another group are resolved.
namespace dispatch {

// no override: the call applies the getter's summary; two slots are in use, so the loop over them
// in the caller below ends within the number of loop iterations the analysis follows
class Plain {
 public:
  virtual ~Plain() {}
  virtual Slot* slot_at(unsigned id) { return &slots_[id % count_]; }
  virtual unsigned count() const { return count_; }
  virtual int handle() const { return handle_; }

 private:
  Slot slots_[4] = {};
  unsigned count_ = 2;
  int handle_ = 0;
};

class PlainClient {
 public:
  explicit PlainClient(Plain* table) : table_(table) {}
  int read_slot_ok(unsigned i) {
    Slot* slot = table_->slot_at(i);
    return slot->value;
  }
  int read_count_ok() {
    unsigned n = table_->count();
    return n > 2 ? 1 : 0;
  }
  int read_handle_ok() {
    int h = table_->handle();
    return h == 3 ? 1 : 0;
  }
  int loop_over_slots_ok() {
    int sum = 0;
    for (unsigned i = 0; i < table_->count(); i++) {
      Slot* slot = table_->slot_at(i);
      sum += slot->value;
    }
    return sum;
  }

 private:
  Plain* table_;
};

int plain_client_reached_ok(unsigned i) {
  Plain table;
  PlainClient client(&table);
  int total = client.read_slot_ok(i) + client.read_count_ok() + client.read_handle_ok() +
              client.loop_over_slots_ok();
  return total;
}

// an abstract base overridden in this file: the call is unknown unless the dynamic type is known
class Abstract {
 public:
  virtual ~Abstract() {}
  virtual Slot* slot_at(unsigned id) = 0;
  virtual unsigned count() const = 0;
};

class AbstractImpl : public Abstract {
 public:
  Slot* slot_at(unsigned id) override { return &slots_[id % count_]; }
  unsigned count() const override { return count_; }

 private:
  Slot slots_[4] = {};
  unsigned count_ = 4;
};

class AbstractClient {
 public:
  explicit AbstractClient(Abstract* table) : table_(table) {}
  int read_slot_ok(unsigned i) {
    Slot* slot = table_->slot_at(i);
    return slot->value;
  }
  int read_count_ok() {
    unsigned n = table_->count();
    return n > 2 ? 1 : 0;
  }

 private:
  Abstract* table_;
};

int known_dynamic_type_ok(unsigned i) {
  AbstractImpl impl;
  AbstractClient client(&impl);
  int total = client.read_slot_ok(i) + client.read_count_ok();
  return total;
}

// a defined getter overridden in this file
class Overridden {
 public:
  virtual ~Overridden() {}
  virtual Slot* slot_at(unsigned id) { return &slots_[id % count_]; }

 protected:
  Slot slots_[4] = {};
  unsigned count_ = 4;
};

class OverriddenChild : public Overridden {
 public:
  Slot* slot_at(unsigned id) override { return Overridden::slot_at(id + 1); }
};

class OverriddenClient {
 public:
  explicit OverriddenClient(Overridden* table) : table_(table) {}
  int read_slot_ok(unsigned i) {
    Slot* slot = table_->slot_at(i);
    return slot->value;
  }

 private:
  Overridden* table_;
};

int overridden_client_reached_ok(unsigned i) {
  OverriddenChild table;
  OverriddenClient client(&table);
  int total = client.read_slot_ok(i);
  return total;
}

// declared-only getters: the call has no summary
class DeclaredOnly {
 public:
  virtual ~DeclaredOnly();
  virtual Slot* slot_at(unsigned id);
  virtual unsigned count() const;
};

class DeclaredOnlyClient {
 public:
  explicit DeclaredOnlyClient(DeclaredOnly* table) : table_(table) {}
  int read_slot_ok(unsigned i) {
    Slot* slot = table_->slot_at(i);
    return slot->value;
  }
  int read_count_ok() {
    unsigned n = table_->count();
    return n > 2 ? 1 : 0;
  }

 private:
  DeclaredOnly* table_;
};

int declared_only_client_reached_ok(unsigned i) {
  DeclaredOnly table;
  DeclaredOnlyClient client(&table);
  int total = client.read_slot_ok(i) + client.read_count_ok();
  return total;
}

// a struct holding a pointer, returned by value
struct Ports {
  unsigned num;
  Slot** outs;
};

class ByValue {
 public:
  virtual ~ByValue() {}
  virtual Ports ports() const { return ports_; }

 private:
  Ports ports_ = {};
};

class ByValueClient {
 public:
  explicit ByValueClient(ByValue* table) : table_(table) {}
  int read_ports_ok() {
    Ports p = table_->ports();
    return p.num > 0 ? p.outs[0]->value : 0;
  }

 private:
  ByValue* table_;
};

int by_value_client_reached_ok() {
  ByValue table;
  ByValueClient client(&table);
  int total = client.read_ports_ok();
  return total;
}

// a struct filled through an out-parameter of a virtual method
class OutParam {
 public:
  virtual ~OutParam() {}
  virtual void get_ports(Ports* out) {
    out->num = num_;
    out->outs = outs_;
  }

 private:
  unsigned num_ = 0;
  Slot** outs_ = nullptr;
};

class OutParamClient {
 public:
  explicit OutParamClient(OutParam* table) : table_(table) {}
  int fill_ports_ok() {
    Ports p;
    table_->get_ports(&p);
    return p.num > 0 ? p.outs[0]->value : 0;
  }

 private:
  OutParam* table_;
};

int out_param_client_reached_ok() {
  OutParam table;
  OutParamClient client(&table);
  int total = client.fill_ports_ok();
  return total;
}

} // namespace dispatch

// The shape of the receiver, of the getter and of the statement around the call.
namespace receivers {

// minimal stand-ins for an owning pointer, a shared pointer and a mutex with a scoped lock
template <typename T>
class UniqueHandle {
 public:
  explicit UniqueHandle(T* p) : p_(p) {}
  UniqueHandle(const UniqueHandle&) = delete;
  UniqueHandle& operator=(const UniqueHandle&) = delete;
  ~UniqueHandle() { delete p_; }
  T* operator->() const { return p_; }

 private:
  T* p_;
};

template <typename T>
struct SharedBlock {
  T* object;
  int count;
};

template <typename T>
class SharedHandle {
 public:
  explicit SharedHandle(SharedBlock<T>* block) : block_(block) { block_->count++; }
  SharedHandle(const SharedHandle&) = delete;
  SharedHandle& operator=(const SharedHandle&) = delete;
  ~SharedHandle() { block_->count--; }
  T* operator->() const { return block_->object; }

 private:
  SharedBlock<T>* block_;
};

class Mutex {
 public:
  void lock();
  void unlock();
};

class LockGuard {
 public:
  explicit LockGuard(Mutex& mutex) : mutex_(mutex) { mutex_.lock(); }
  ~LockGuard() { mutex_.unlock(); }

 private:
  Mutex& mutex_;
};

// two slots are in use, as in dispatch::Plain
class Table {
 public:
  virtual ~Table() {}
  virtual Slot* slot_at(unsigned id) { return &slots_[id % count_]; }
  virtual Slot& slot_ref(unsigned id) { return slots_[id % count_]; }
  virtual Slot* slot_locked(unsigned id) {
    LockGuard lock(mutex_);
    return &slots_[id % count_];
  }
  virtual Slot* slot_with_local(unsigned id) {
    unsigned index = id % count_;
    Slot* result = &slots_[index];
    return result;
  }
  virtual unsigned count() const { return count_; }

 private:
  Mutex mutex_;
  Slot slots_[4] = {};
  unsigned count_ = 2;
};

#define UNINIT_VIRTUAL_GETTER_CHECK_OR_RETURN(cond, ret) \
  do {                                                   \
    if (!(cond)) {                                       \
      return ret;                                        \
    }                                                    \
  } while (0)

class Client {
 public:
  Client(Table* table, Table* owned, SharedBlock<Table>* shared)
      : table_(table), owned_(owned), shared_(shared) {}
  int unique_receiver_ok(unsigned i) {
    Slot* slot = owned_->slot_at(i);
    return slot->value;
  }
  int shared_receiver_ok(unsigned i) {
    Slot* slot = shared_->slot_at(i);
    return slot->value;
  }
#if __cplusplus >= 201703L
  int if_init_ok(unsigned i) {
    if (Slot* slot = table_->slot_at(i); slot != nullptr) {
      return slot->value;
    }
    return 0;
  }
#endif
  int condition_decl_ok(unsigned i) {
    if (Slot* slot = table_->slot_at(i)) {
      return slot->value;
    }
    return 0;
  }
  int reference_ok(unsigned i) {
    Slot& slot = table_->slot_ref(i);
    return slot.value;
  }
  int switch_case_ok(int mode, unsigned i) {
    switch (mode) {
      case 0: {
        Slot* slot = table_->slot_at(i);
        return slot->value;
      }
      case 1: {
        Slot* slot = table_->slot_at(i + 1);
        return slot->state;
      }
      default:
        break;
    }
    return 0;
  }
  int ternary_ok(bool b, unsigned i) {
    Slot* slot = b ? table_->slot_at(i) : table_->slot_at(0);
    return slot->value;
  }
  int macro_check_ok(unsigned i) {
    Slot* slot = table_->slot_at(i);
    UNINIT_VIRTUAL_GETTER_CHECK_OR_RETURN(slot != nullptr, -1);
    return slot->value;
  }
  int lambda_ok(unsigned i) {
    Table* table = table_;
    auto read = [table](unsigned j) -> int {
      Slot* slot = table->slot_at(j);
      return slot->value;
    };
    return read(i);
  }
  int locked_getter_ok(unsigned i) {
    Slot* slot = table_->slot_locked(i);
    return slot->value;
  }
  int local_in_getter_ok(unsigned i) {
    Slot* slot = table_->slot_with_local(i);
    return slot->value;
  }
  int loop_write_ok() {
    int sum = 0;
    for (unsigned i = 0; i < table_->count(); i++) {
      Slot* slot = table_->slot_at(i);
      if (slot->state == 0) {
        continue;
      }
      slot->value = 1;
      sum += slot->value;
    }
    return sum;
  }

 private:
  Table* table_;
  UniqueHandle<Table> owned_;
  SharedHandle<Table> shared_;
};

#undef UNINIT_VIRTUAL_GETTER_CHECK_OR_RETURN

int client_reached_ok(unsigned i) {
  Table table;
  Table shared_table;
  SharedBlock<Table> block = {&shared_table, 1};
  Client client(&table, new Table(), &block);
  int total = client.unique_receiver_ok(i) + client.shared_receiver_ok(i);
  total += client.reference_ok(i) + client.switch_case_ok(0, i) + client.switch_case_ok(1, i) +
           client.ternary_ok(true, i) + client.locked_getter_ok(i) + client.local_in_getter_ok(i) +
           client.loop_write_ok();
  // The methods that compare the result with null come last: after such a comparison, a path on
  // which the result is null is kept, and a later read through the same getter would be reported
  // on it as a (suppressed) null dereference.
  total += client.condition_decl_ok(i) + client.macro_check_ok(i);
#if __cplusplus >= 201703L
  total += client.if_init_ok(i);
#endif
  return total;
}

int lambda_client_reached_ok(unsigned i) {
  Table table;
  Table shared_table;
  SharedBlock<Table> block = {&shared_table, 1};
  Client client(&table, new Table(), &block);
  int total = client.lambda_ok(i);
  return total;
}

} // namespace receivers

// a struct with an array member, left unfilled by the _bad control at the end of this file
struct PortSet {
  unsigned num;
  Slot* outs[4];
  Slot** extra;
};

// The form of the declaration that receives the result, and aggregates initialized with {}.
namespace initializers {

enum class Kind { First, Second };

class Table {
 public:
  virtual ~Table() {}
  virtual Slot* slot_at(unsigned id) { return &slots_[id % count_]; }
  virtual Slot* slot_def(unsigned id, bool wrap = true) {
    return wrap ? &slots_[id % count_] : &slots_[0];
  }
  virtual Slot* slot_for(Kind kind) { return kind == Kind::First ? &slots_[0] : &slots_[1]; }
  virtual Slot* slot_noexcept(unsigned id) noexcept { return &slots_[id % count_]; }
  virtual int handle() const { return handle_; }
  virtual unsigned long long count64() const { return count_; }

 private:
  Slot slots_[4] = {};
  unsigned count_ = 4;
  int handle_ = 0;
};

class Filler {
 public:
  virtual ~Filler() {}
  virtual void fill(PortSet* ports) {
    ports->num = 1;
    ports->outs[0] = nullptr;
  }
};

class Client {
 public:
  Client(Table* table, Filler* filler) : table_(table), filler_(filler) {}
  int default_arg_ok(unsigned i) {
    Slot* slot = table_->slot_def(i);
    return slot->value;
  }
  int statement_expr_ok(unsigned i) {
    Slot* slot = ({
      Slot* t = table_->slot_at(i);
      t;
    });
    return slot->value;
  }
  int cast_ok(unsigned i) {
    Slot* slot = static_cast<Slot*>(table_->slot_at(i));
    return slot->value;
  }
  int auto_ok(unsigned i) {
    auto* slot = table_->slot_at(i);
    return slot->value;
  }
  int brace_ok(unsigned i) {
    Slot* slot{table_->slot_at(i)};
    return slot->value;
  }
  int paren_ok(unsigned i) {
    Slot* slot(table_->slot_at(i));
    return slot->value;
  }
  int const_local_ok(unsigned i) {
    Slot* const slot = table_->slot_at(i);
    return slot->value;
  }
  int enum_arg_ok() {
    Slot* slot = table_->slot_for(Kind::Second);
    return slot->value;
  }
  int noexcept_ok(unsigned i) {
    Slot* slot = table_->slot_noexcept(i);
    return slot->value;
  }
  int scalar_getters_ok() {
    int h = table_->handle();
    unsigned long long n = table_->count64();
    return (h == 3 && n > 2) ? 1 : 0;
  }
  int expect_ok(unsigned i) {
    Slot* slot = table_->slot_at(i);
    if (__builtin_expect(slot == nullptr, 0)) {
      return -1;
    }
    return slot->value;
  }
  int filled_aggregate_ok() {
    PortSet ports = {};
    filler_->fill(&ports);
    return ports.num > 0 && ports.outs[0] != nullptr ? ports.outs[0]->value : 0;
  }
  int value_init_aggregate_ok() {
    PortSet ports{};
    return ports.extra != nullptr ? 1 : static_cast<int>(ports.num);
  }
  int zero_aggregate_ok() {
    PortSet ports = {};
    return ports.extra != nullptr ? 1 : static_cast<int>(ports.num);
  }
  int local_struct_array_ok() {
    Slot slots[4] = {};
    return slots[1].value;
  }

 private:
  Table* table_;
  Filler* filler_;
};

int client_reached_ok(unsigned i) {
  Table table;
  Filler filler;
  Client client(&table, &filler);
  int total = client.default_arg_ok(i) + client.statement_expr_ok(i) + client.cast_ok(i) +
              client.auto_ok(i) + client.brace_ok(i) + client.paren_ok(i) +
              client.const_local_ok(i) + client.enum_arg_ok() + client.noexcept_ok(i) +
              client.scalar_getters_ok() + client.expect_ok(i) + client.filled_aggregate_ok() +
              client.value_init_aggregate_ok() + client.zero_aggregate_ok() +
              client.local_struct_array_ok();
  return total;
}

} // namespace initializers

// The returned pointer and its store, for objects in storage that starts uninitialized. Member
// arrays carry no uninitialized state (see the FN_ case below), so these cases do not depend on
// the arrays' initializer. The classes are trivially destructible, so the storage is released
// directly.
namespace storage {

class Table {
 public:
  Table() : count_(4) {}
  virtual Slot* slot_at(unsigned id) { return &slots_[id % count_]; }
  virtual unsigned count() const { return count_; }

 private:
  Slot slots_[4] = {};
  unsigned count_;
};

int new_object_ok(unsigned i) {
  Table* t = new Table();
  Slot* slot = t->slot_at(i);
  int v = slot->value;
  delete t;
  return v;
}

int malloc_sized_placement_ok(unsigned i) {
  void* mem = malloc(sizeof(Table));
  if (mem == nullptr) {
    return 0;
  }
  Table* t = new (mem) Table();
  Slot* slot = t->slot_at(i);
  int v = slot->value;
  free(mem);
  return v;
}

int malloc_untyped_placement_ok(unsigned i, unsigned long n) {
  if (n < sizeof(Table)) {
    return 0;
  }
  void* mem = malloc(n);
  if (mem == nullptr) {
    return 0;
  }
  Table* t = new (mem) Table();
  Slot* slot = t->slot_at(i);
  int v = slot->value;
  free(mem);
  return v;
}

int buffer_placement_ok(unsigned i) {
  alignas(Table) char buf[sizeof(Table)];
  Table* t = new (buf) Table();
  Slot* slot = t->slot_at(i);
  return slot->value;
}

int local_object_ok(unsigned i) {
  Table t;
  Slot* slot = t.slot_at(i);
  return slot->value;
}

class Client {
 public:
  explicit Client(Table* table) : table_(table) {}
  int read_slot(unsigned i) {
    Slot* slot = table_->slot_at(i);
    return slot->value;
  }

 private:
  Table* table_;
};

int client_of_malloc_object_ok(unsigned i, unsigned long n) {
  if (n < sizeof(Table)) {
    return 0;
  }
  void* mem = malloc(n);
  if (mem == nullptr) {
    return 0;
  }
  Table* t = new (mem) Table();
  Client client(t);
  int v = client.read_slot(i);
  free(mem);
  return v;
}

struct Ports {
  unsigned num;
  Slot* outs;
};

class Holder {
 public:
  Holder() {}
  virtual Ports* ports_at(unsigned i) { return &ports_[i % 4]; }

 private:
  Ports ports_[4] = {};
};

int holder_ports_ok(unsigned i, unsigned long n) {
  if (n < sizeof(Holder)) {
    return 0;
  }
  void* mem = malloc(n);
  if (mem == nullptr) {
    return 0;
  }
  Holder* h = new (mem) Holder();
  Ports* ports = h->ports_at(i);
  int r = ports->outs == nullptr ? 0 : 1;
  free(mem);
  return r;
}

// A member array really left uninitialized: member arrays carry no uninitialized state, so this
// read is not reported.
class Bare {
 public:
  Bare() : count_(4) {}
  virtual Slot* slot_at(unsigned id) { return &slots_[id % count_]; }

 private:
  Slot slots_[4];
  unsigned count_;
};

int FN_member_array_left_uninitialized_bad(unsigned i) {
  Bare b;
  Slot* slot = b.slot_at(i);
  return slot->value;
}

} // namespace storage

// The getter really returns an uninitialized member. The constructor is user-provided, so the
// members are not initialized, and there are two of them, as a class with a single scalar member
// is not tracked.
struct Raw {
  Raw() {}
  int value;
  int other;
  virtual int get() const { return value; }
};

int getter_returns_uninit_member_bad() {
  Raw r;
  return r.get();
}

class RawClient {
 public:
  explicit RawClient(Raw* raw) : raw_(raw) {}
  int read() { return raw_->get(); }

 private:
  Raw* raw_;
};

int getter_through_member_pointer_bad() {
  Raw r;
  RawClient client(&r);
  return client.read();
}

// the result of the getter is stored on one path only
int getter_result_stored_on_one_path_bad(dispatch::Plain* table, bool b) {
  Slot* slot;
  if (b) {
    slot = table->slot_at(0);
  }
  return slot->value;
}

int slot_field_uninit_bad() {
  Slot s;
  Slot* p = &s;
  return p->value;
}

int unfilled_aggregate_bad() {
  PortSet ports;
  return static_cast<int>(ports.num);
}

} // namespace uninit_virtual_getter
