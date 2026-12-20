/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Reads through pointer arithmetic, e.g. a serialized table that finds a field through an offset
// stored in its buffer. A table overlays bytes: its first 4 bytes are a signed offset back to a
// vtable, whose first u16 is its size in bytes and whose u16 at byte `field` is the field's offset
// in the table (0 = absent). The getter of an absent field returns null, so code checks a getter and
// then calls it again. ArithTable reads the vtable at `data_ - off` and the slot at `vt + field`;
// IndexTable reads the same bytes as `&data_[-off]` and `vt[field / 2]`.

extern "C" void* memset(void* s, int c, unsigned long n);

namespace pointer_arith_read_memo {

typedef unsigned char u8;
typedef unsigned short u16;
typedef int i32;
typedef unsigned int u32;

template <typename T>
static inline T rd(const u8* p) {
  return *reinterpret_cast<const T*>(p);
}

struct Str {
  u32 len;
  u32 size() const { return len; }
};

struct ArithTable {
  const u8* vtable() const { return data_ - rd<i32>(data_); }
  u16 field_offset(u16 field) const {
    const u8* vt = vtable();
    u16 vtsize = rd<u16>(vt);
    return field < vtsize ? rd<u16>(vt + field) : 0;
  }
  template <typename P>
  P pointer(u16 field) const {
    u16 off = field_offset(field);
    const u8* p = data_ + off;
    return off ? reinterpret_cast<P>(p + rd<u32>(p)) : nullptr;
  }
  u8 data_[1];
};

struct IndexTable {
  const u8* vtable() const { return &data_[-rd<i32>(data_)]; }
  u16 field_offset(u16 field) const {
    const u16* vt = reinterpret_cast<const u16*>(vtable());
    u16 vtsize = vt[0];
    return field < vtsize ? vt[field / 2] : 0;
  }
  template <typename P>
  P pointer(u16 field) const {
    u16 off = field_offset(field);
    const u8* p = &data_[off];
    return off ? reinterpret_cast<P>(p + rd<u32>(p)) : nullptr;
  }
  u8 data_[1];
};

struct Item : ArithTable {
  enum { VT_NAME = 4, VT_TAG = 6, VT_CHILD = 8 };
  const Str* name() const { return pointer<const Str*>(VT_NAME); }
  const Str* tag() const { return pointer<const Str*>(VT_TAG); }
  const Item* child() const { return pointer<const Item*>(VT_CHILD); }
};

struct IItem : IndexTable {
  enum { VT_NAME = 4, VT_TAG = 6 };
  const Str* name() const { return pointer<const Str*>(VT_NAME); }
  const Str* tag() const { return pointer<const Str*>(VT_TAG); }
};

// a scalar field and a union-style accessor that reads the type field again
struct UItem : ArithTable {
  enum { VT_KIND = 4, VT_VALUE = 6 };
  template <typename T>
  T field(u16 f, T def) const {
    u16 off = field_offset(f);
    return off ? rd<T>(data_ + off) : def;
  }
  u8 kind() const { return field<u8>(VT_KIND, 0); }
  const Str* value() const { return pointer<const Str*>(VT_VALUE); }
  const Str* value_as_str() const { return kind() == 1 ? value() : nullptr; }
};

template <typename T>
const T* root(const u8* buf) {
  return reinterpret_cast<const T*>(buf + rd<u32>(buf));
}

// no bodies
const u8* src();
const u8* src_a();
const u8* src_b();
u8* src_mutable();
void fill(u8* buf);
void observe(const u8* buf);
void inspect(const Item* t);
void log_text(const char* s);
void scribble(u8* buf);
const u8* next_buffer();
const volatile u8* src_volatile();
void clear_saved();
extern u8 g_buf[8];
void use(u32 x);
void sink(bool b);

int g;
int* pick(int x) { return x ? &g : nullptr; }

// the byte at p + 4 against the byte p[4]
int* get_arith(const u8* p) { return *(p + 4) ? &g : nullptr; }
int* get_index(const u8* p) { return p[4] ? &g : nullptr; }

// ---- checked, then called again: the second call reads the same bytes -------------------------

void recall_fresh_ok() {
  const Item* t = root<Item>(src());
  if (t->name()) {
    use(t->name()->size());
  }
}

void recall_param_ok(const Item& t) {
  if (t.name() != nullptr) {
    use(t.name()->size());
  }
}

void recall_param_caller_ok() { recall_param_ok(*root<Item>(src())); }

void recall_param_caller_local_ok() {
  u8 buf[64];
  fill(buf);
  recall_param_ok(*root<Item>(buf));
}

static bool has_name(const Item& t) { return t.name() != nullptr; }

void recall_helper_ok() {
  const Item* t = root<Item>(src());
  if (has_name(*t)) {
    use(t->name()->size());
  }
}

static u32 size_or_zero(const Str* s) { return s ? s->size() : 0; }

void recall_size_or_zero_ok() {
  const Item* t = root<Item>(src());
  if (size_or_zero(t->name()) > 0) {
    use(t->name()->size());
  }
}

void recall_nested_ok() {
  const Item* t = root<Item>(src());
  if (t->child() && t->child()->name()) {
    use(t->child()->name()->size());
  }
}

// a store to a local between the two calls does not touch the table
void recall_after_local_store_ok() {
  const Item* t = root<Item>(src());
  const Str* s = t->name();
  if (s) {
    use(t->name()->size());
  }
}

void scalar_recall_ok() {
  const UItem* t = root<UItem>(src());
  if (t->kind() == 1) {
    if (t->kind() != 1) {
      use(*pick(0)); // unreachable if the two reads agree
    }
  }
}

void union_switch_recall_ok() {
  const UItem* t = root<UItem>(src());
  if (t->kind() == 1) {
    const Str* s = t->value_as_str();
    if (s) {
      use(s->size());
    }
  }
}

void byte_twice_ok() {
  const u8* p = src();
  if (get_arith(p)) {
    use(*get_arith(p));
  }
}

// the caller reads the byte itself, then a callee reads it again
void caller_checked_byte_ok() {
  const u8* p = src();
  if (*(p + 4) != 0) {
    use(*get_arith(p));
  }
}

struct Holder {
  const Item* item_;
  const IItem* iitem_;

  void recall_member_ok() const {
    if (item_->name()) {
      use(item_->name()->size());
    }
  }

  void index_recall_member_ok() const {
    if (iitem_->name()) {
      use(iitem_->name()->size());
    }
  }

  void unchecked_member_bad() const { use(item_->name()->size()); }

  // latent: an index read of a member table is kept in the precondition
  void index_unchecked_member_bad() const { use(iitem_->name()->size()); }
};

// the index form keeps its read in the precondition, so it was never reported
void index_recall_fresh_ok() {
  const IItem* t = root<IItem>(src());
  if (t->name()) {
    use(t->name()->size());
  }
}

void index_recall_param_ok(const IItem& t) {
  if (t.name() != nullptr) {
    use(t.name()->size());
  }
}

void index_byte_twice_ok() {
  const u8* p = src();
  if (get_index(p)) {
    use(*get_index(p));
  }
}

// ---- unchecked reads of an absent field stay reported, as before ------------------------------

void unchecked_local_bad() {
  u8 buf[64];
  fill(buf);
  const Item* t = root<Item>(buf);
  use(t->name()->size());
}

void unchecked_fresh_bad() { use(root<Item>(src())->name()->size()); }

void unchecked_param_ref_bad(const Item& t) { use(t.name()->size()); }

void unchecked_param_ptr_bad(const Item* t) { use(t->name()->size()); }

void byte_unchecked_param_bad(const u8* p) { use(*get_arith(p)); }

void byte_unguarded_bad() { use(*get_arith(src())); }

void index_unchecked_local_bad() {
  u8 buf[64];
  fill(buf);
  const IItem* t = root<IItem>(buf);
  use(t->name()->size());
}

void index_unchecked_fresh_bad() { use(root<IItem>(src())->name()->size()); }

// latent: see index_unchecked_member_bad
void index_unchecked_param_bad(const IItem& t) { use(t.name()->size()); }

void index_byte_unchecked_param_bad(const u8* p) { use(*get_index(p)); }

// the first use is reported; the second one repeats it
void unchecked_then_repeated_bad() {
  const Item* t = root<Item>(src());
  use(t->name()->size());
  use(t->name()->size());
}

// ---- the check does not cover the second read ----------------------------------------------

void other_field_bad() {
  const Item* t = root<Item>(src());
  if (t->name()) {
    use(t->tag()->size());
  }
}

void other_table_bad() {
  const Item* t1 = root<Item>(src_a());
  const Item* t2 = root<Item>(src_b());
  if (t1->name()) {
    use(t2->name()->size());
  }
}

void byte_other_buffer_bad() {
  const u8* p = src_a();
  const u8* q = src_b();
  if (get_arith(p)) {
    use(*get_arith(q));
  }
}

void byte_other_param_bad(const u8* p, const u8* q) {
  if (get_arith(p)) {
    use(*get_arith(q));
  }
}

void unrelated_constants_bad() {
  if (pick(1)) {
    use(*pick(0));
  }
}

void inverted_guard_bad() {
  const Item* t = root<Item>(src());
  if (!t->name()) {
    use(t->name()->size());
  }
}

// found absent, then called again: still absent
void absent_then_recalled_bad() {
  const Item* t = root<Item>(src());
  if (t->name()) {
    return;
  }
  use(t->name()->size());
}

// the type field is checked, the value field never is
void union_kind_then_value_bad() {
  const UItem* t = root<UItem>(src());
  if (t->kind() == 1) {
    use(t->value_as_str()->size());
  }
}

// a callee looked at the field, the caller uses it without a check
void callee_looked_then_unchecked_bad() {
  const Item* t = root<Item>(src());
  sink(has_name(*t));
  use(t->name()->size());
}

// checked on one branch only
void checked_on_one_branch_bad(bool flag) {
  const Item* t = root<Item>(src());
  if (flag) {
    if (!t->name()) {
      return;
    }
  }
  use(t->name()->size());
}

// an unknown call may write the buffer
void rewritten_between_bad() {
  u8* buf = src_mutable();
  const Item* t = root<Item>(buf);
  if (t->name()) {
    scribble(buf);
    use(t->name()->size());
  }
}

// an unknown call given the buffer through a pointer to const may still write it, through a cast
void const_arg_rewrite_between_bad() {
  const u8* buf = src();
  const Item* t = root<Item>(buf);
  if (t->name()) {
    observe(buf);
    use(t->name()->size());
  }
}

static void inspect_table(const Item* t) { inspect(t); }

// the same in a callee, given the table
void const_arg_rewrite_in_callee_bad() {
  const Item* t = root<Item>(src());
  if (t->name()) {
    inspect_table(t);
    use(t->name()->size());
  }
}

// the buffer itself is written after the check
void buffer_written_between_bad(u32 k) {
  u8* buf = src_mutable();
  const Item* t = root<Item>(buf);
  if (t->name()) {
    buf[k] = 0;
    use(t->name()->size());
  }
}

// any unknown call may write any byte, also when it is given other memory
void unknown_calls_between_bad() {
  const Item* t = root<Item>(src_a());
  if (t->name()) {
    observe(src_b());
    log_text("name");
    use(t->name()->size());
  }
}

// an unknown call without arguments may write a global buffer
void global_buffer_cleared_between_bad() {
  if (get_arith(g_buf)) {
    clear_saved();
    use(*get_arith(g_buf));
  }
}

// two results of one unknown call are only assumed to be the same buffer
void same_source_called_twice_bad() {
  const u8* p = next_buffer();
  const u8* q = next_buffer();
  if (get_arith(p)) {
    use(*get_arith(q));
  }
}

// the byte a callee read and returned is not what its buffer holds after the callee wrote it
static u8 byte_then_observed(const u8* p) {
  u8 b = *(p + 4);
  observe(p);
  return b;
}

static u8 byte_then_index_store(u8* p) {
  u8 b = *(p + 4);
  p[4] = 0;
  return b;
}

static u8 byte_then_arith_store(u8* p) {
  u8 b = *(p + 4);
  *(p + 4) = 0;
  return b;
}

void read_then_unknown_call_in_callee_bad() {
  const u8* p = src();
  if (byte_then_observed(p)) {
    use(*get_arith(p));
  }
}

void read_then_index_store_in_callee_bad() {
  u8* p = src_mutable();
  if (byte_then_index_store(p)) {
    use(*get_arith(p));
  }
}

void read_then_arith_store_in_callee_bad() {
  u8* p = src_mutable();
  if (byte_then_arith_store(p)) {
    use(*get_arith(p));
  }
}

// reads of different widths, signedness or addresses are different reads
static u8 low_byte(const u16* p) { return *reinterpret_cast<const u8*>(p + 1); }
static u16 word(const u16* p) { return *(p + 1); }
static u8 byte_one(const u16* p) { return *(reinterpret_cast<const u8*>(p) + 1); }
static signed char signed_byte(const signed char* p) { return *(p + 4); }
static u8 unsigned_byte(const signed char* p) { return *reinterpret_cast<const u8*>(p + 4); }

void byte_then_word_bad() {
  const u16* p = reinterpret_cast<const u16*>(src());
  if (!low_byte(p) && word(p)) {
    use(*pick(0));
  }
}

void signed_then_unsigned_bad() {
  const signed char* p = reinterpret_cast<const signed char*>(src());
  if (signed_byte(p) < 0 && unsigned_byte(p) > 0) {
    use(*pick(0));
  }
}

void byte_step_then_word_step_bad() {
  const u16* p = reinterpret_cast<const u16*>(src());
  if (byte_one(p) && !low_byte(p)) {
    use(*pick(0));
  }
}

// volatile memory may change between two reads with no store
static u8 volatile_byte(const volatile u8* p) { return *(p + 4); }

void volatile_reads_bad() {
  const volatile u8* p = src_volatile();
  if (volatile_byte(p) && !volatile_byte(p)) {
    use(*pick(0));
  }
}

// a sized fill of the buffer writes all of its bytes
void local_buffer_filled_between_bad() {
  u8 buf[64];
  fill(buf);
  const Item* t = root<Item>(buf);
  if (t->name()) {
    memset(buf, 0, sizeof(buf));
    use(t->name()->size());
  }
}

// A value of the caller that is 0 on the path where a field is absent, such as a flag that is false,
// leaves the issues on that path reported.
struct Owner {
  bool flag_;
  const Item* item_;

  void flag_false_then_unchecked_bad() const {
    if (!flag_) {
      use(item_->name()->size());
    }
  }

  void flag_true_then_unchecked_bad() const {
    if (flag_) {
      use(item_->name()->size());
    }
  }

  // the bug is not in the getter but on the path where its field is absent
  void flag_false_absent_then_other_null_bad() const {
    if (!flag_ && !item_->name()) {
      use(*pick(0));
    }
  }
};

// ---- known limitations --------------------------------------------------------------------

// Known false positive, by design: a getter called without a check on a table passed by the caller
// is reported in the callee, whatever its callers check.
static u32 FP_name_size_checked_by_caller(const Item& t) { return t.name()->size(); }

void name_size_after_check_ok() {
  const Item* t = root<Item>(src());
  if (t->name()) {
    use(FP_name_size_checked_by_caller(*t));
  }
}

// Known false negative: bytes read through an index are ordinary memory, which an unknown call with
// a const argument is assumed not to write, so a rewrite of the buffer through a cast goes unseen
// (unlike in const_arg_rewrite_between_bad, where they are read through pointer arithmetic).
void FN_index_const_arg_rewrite_bad() {
  const u8* buf = src();
  const IItem* t = root<IItem>(buf);
  if (t->name()) {
    observe(buf);
    use(t->name()->size());
  }
}

} // namespace pointer_arith_read_memo
