/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>
#include <vector>

// A FlatBuffers table after the library: a field is found through the vtable at `data_ - soffset`;
// a getter is null when its field is absent, so code checks it and calls it again. Unlike the
// library's, `GetPointer` here is one const method, with no const overload forwarding to another.
namespace flatbuffers {

template <typename T>
T ReadScalar(const void* p) {
  return *reinterpret_cast<const T*>(p);
}

template <typename T>
void WriteScalar(void* p, T t) {
  *reinterpret_cast<T*>(p) = t;
}

class Table {
 public:
  const uint8_t* GetVTable() const {
    return data_ - ReadScalar<int32_t>(data_);
  }

  uint16_t GetOptionalFieldOffset(uint16_t field) const {
    auto vtable = GetVTable();
    auto vtsize = ReadScalar<uint16_t>(vtable);
    return field < vtsize ? ReadScalar<uint16_t>(vtable + field) : 0;
  }

  template <typename T>
  T GetField(uint16_t field, T defaultval) const {
    auto field_offset = GetOptionalFieldOffset(field);
    return field_offset ? ReadScalar<T>(data_ + field_offset) : defaultval;
  }

  template <typename P>
  P GetPointer(uint16_t field) const {
    auto field_offset = GetOptionalFieldOffset(field);
    auto p = data_ + field_offset;
    return field_offset
               ? reinterpret_cast<P>(p + ReadScalar<uint32_t>(p))
               : nullptr;
  }

  template <typename P>
  P GetStruct(uint16_t field) const {
    auto field_offset = GetOptionalFieldOffset(field);
    auto p = data_ + field_offset;
    return field_offset ? reinterpret_cast<P>(p) : nullptr;
  }

 private:
  uint8_t data_[1];
};

template <typename T>
struct Vector {
  uint32_t size() const { return ReadScalar<uint32_t>(this); }
  const T* data() const {
    return reinterpret_cast<const T*>(reinterpret_cast<const uint8_t*>(this) + 4);
  }
  // for a vector of tables
  const T* Get(uint32_t i) const {
    auto p = reinterpret_cast<const uint8_t*>(this) + 4 + 4 * i;
    return reinterpret_cast<const T*>(p + ReadScalar<uint32_t>(p));
  }
};

template <typename T>
const T* GetRoot(const void* buf) {
  auto p = reinterpret_cast<const uint8_t*>(buf);
  return reinterpret_cast<const T*>(p + ReadScalar<uint32_t>(p));
}

template <typename T>
T* GetMutableRoot(void* buf) {
  auto p = reinterpret_cast<uint8_t*>(buf);
  return reinterpret_cast<T*>(p + ReadScalar<uint32_t>(p));
}

} // namespace flatbuffers

namespace flatbuffers_field_offset {

struct Pose {
  double x;
};

struct Names {
  int32_t count;
};

// what a schema compiler generates for a table with a struct field, a table field and a scalar
struct Item : private flatbuffers::Table {
  const Pose* pose() const { return GetStruct<const Pose*>(4); }
  const Pose* other_pose() const { return GetStruct<const Pose*>(6); }
  const Names* names() const { return GetPointer<const Names*>(8); }
  int32_t id() const { return GetField<int32_t>(10, 0); }
  const flatbuffers::Vector<float>* values() const {
    return GetPointer<const flatbuffers::Vector<float>*>(12);
  }
  const Item* child() const { return GetPointer<const Item*>(14); }

  uint8_t* mutable_vtable() { return const_cast<uint8_t*>(GetVTable()); }

  // takes the field out of the table by clearing its slot in the vtable
  void erase_pose() {
    auto* vtable = const_cast<uint8_t*>(GetVTable());
    flatbuffers::WriteScalar<uint16_t>(vtable + 4, 0);
  }

  // the same, between the check and the second call
  double checked_then_vtable_rewritten_bad() {
    if (!pose()) {
      return 0.0;
    }
    auto* vtable = const_cast<uint8_t*>(GetVTable());
    flatbuffers::WriteScalar<uint16_t>(vtable + 4, 0);
    return pose()->x;
  }
};

const Item* item_of(const std::vector<uint8_t>& bytes) {
  return flatbuffers::GetRoot<Item>(bytes.data());
}

std::vector<uint32_t> unknown_list();

double checked_then_repeated_struct_ok(const std::vector<uint8_t>& bytes) {
  const Item* item = item_of(bytes);
  return item->pose() ? item->pose()->x : 0.0;
}

int checked_then_repeated_pointer_ok(const std::vector<uint8_t>& bytes) {
  const Item* item = item_of(bytes);
  if (!item->names()) {
    return 0;
  }
  return item->names()->count;
}

// destroying a vector whose element 0 was read used to give the null a vector-destruction label
double checked_then_repeated_after_vector_ok(const std::vector<uint8_t>& bytes) {
  uint32_t first = unknown_list().front();
  const Item* item = item_of(bytes);
  return item->pose() ? item->pose()->x + first : 0.0;
}

bool has_pose(const Item* item) { return item->pose() != nullptr; }

// the check happens in a callee, and the second call is related to it through the summary
double checked_in_callee_then_repeated_ok(const std::vector<uint8_t>& bytes) {
  const Item* item = item_of(bytes);
  if (!has_pose(item)) {
    return 0.0;
  }
  return item->pose()->x;
}

int count_or_zero(const Item& item) { return item.names() ? item.names()->count : 0; }

// a callee used the same getter on the same table first, then the caller checks it and repeats it
int checked_after_callee_used_it_ok(const std::vector<uint8_t>& bytes) {
  const Item* item = item_of(bytes);
  int n = count_or_zero(*item);
  if (!item->names()) {
    return n;
  }
  return n + item->names()->count;
}

double kept_in_local_ok(const std::vector<uint8_t>& bytes) {
  const Pose* pose = item_of(bytes)->pose();
  return pose ? pose->x : 0.0;
}

int scalar_field_ok(const std::vector<uint8_t>& bytes) {
  return item_of(bytes)->id();
}

double unchecked_bad(const std::vector<uint8_t>& bytes) {
  return item_of(bytes)->pose()->x;
}

double other_field_checked_bad(const std::vector<uint8_t>& bytes) {
  const Item* item = item_of(bytes);
  return item->pose() ? item->other_pose()->x : 0.0;
}

double other_table_checked_bad(const std::vector<uint8_t>& bytes,
                               const std::vector<uint8_t>& other) {
  const Item* item = item_of(bytes);
  const Item* other_item = item_of(other);
  return item->pose() ? other_item->pose()->x : 0.0;
}

// the vtable is rewritten in a callee between the check and the second call: the field is gone
double checked_then_vtable_rewritten_in_callee_bad(std::vector<uint8_t>& bytes) {
  Item* item = flatbuffers::GetMutableRoot<Item>(bytes.data());
  if (!item->pose()) {
    return 0.0;
  }
  item->erase_pose();
  return item->pose()->x;
}

// The table is a parameter, a reference or a member: its getters are checked the same way.
double param_checked_then_repeated_ok(const Item* item) {
  return item->pose() ? item->pose()->x : 0.0;
}

int param_ref_checked_then_repeated_ok(const Item& item) {
  if (!item.names()) {
    return 0;
  }
  return item.names()->count;
}

double param_checked_in_callee_then_repeated_ok(const Item* item) {
  if (!has_pose(item)) {
    return 0.0;
  }
  return item->pose()->x;
}

int size_of(const Names* names) { return names ? names->count : 0; }

// the loop runs only when the field is present
int param_guarded_by_size_then_repeated_ok(const Item* item) {
  int total = 0;
  for (int i = 0; i < size_of(item->names()); i++) {
    total += item->names()->count;
  }
  return total;
}

struct Holder {
  const Item* item_;

  double member_checked_then_repeated_ok() const {
    return item_->pose() ? item_->pose()->x : 0.0;
  }

  double member_unchecked_bad() const { return item_->pose()->x; }
};

// an absent field is a real bug whatever the table is
double param_unchecked_bad(const Item* item) { return item->pose()->x; }

int param_ref_unchecked_bad(const Item& item) { return item.names()->count; }

double param_other_field_checked_bad(const Item* item) {
  return item->pose() ? item->other_pose()->x : 0.0;
}

double param_other_table_checked_bad(const Item* item, const Item* other) {
  return item->pose() ? other->pose()->x : 0.0;
}

double param_checked_then_vtable_rewritten_in_callee_bad(Item* item) {
  if (!item->pose()) {
    return 0.0;
  }
  item->erase_pose();
  return item->pose()->x;
}

// a bug after a checked getter is still reported
double param_bug_after_checked_getter_bad(const Item* item) {
  if (!item->pose()) {
    return 0.0;
  }
  int* p = nullptr;
  return item->pose()->x + *p;
}

template <typename T>
uint32_t size_or_zero(const flatbuffers::Vector<T>* v) {
  return v ? v->size() : 0;
}

template <typename T>
const T* data_or_null(const flatbuffers::Vector<T>* v) {
  return v ? v->data() : nullptr;
}

// the getter is called twice and each result is checked again by a helper
float size_then_data_helpers_ok(const std::vector<uint8_t>& bytes) {
  const Item* item = item_of(bytes);
  uint32_t n = size_or_zero(item->values());
  const float* data = data_or_null(item->values());
  float sum = 0;
  for (uint32_t i = 0; i < n; i++) {
    sum += data[i];
  }
  return sum;
}

struct Items : private flatbuffers::Table {
  const flatbuffers::Vector<Item>* items() const {
    return GetPointer<const flatbuffers::Vector<Item>*>(4);
  }
};

// the same for each table of a vector of tables
float element_size_then_data_helpers_ok(const std::vector<uint8_t>& bytes) {
  const Items* root = flatbuffers::GetRoot<Items>(bytes.data());
  float sum = 0;
  for (uint32_t k = 0, n = size_or_zero(root->items()); k < n; ++k) {
    const Item* item = root->items()->Get(k);
    uint32_t m = size_or_zero(item->values());
    const float* data = data_or_null(item->values());
    for (uint32_t i = 0; i < m; i++) {
      sum += data[i];
    }
  }
  return sum;
}

// a table with six table fields
struct Wide : private flatbuffers::Table {
  const Names* f1() const { return GetPointer<const Names*>(4); }
  const Names* f2() const { return GetPointer<const Names*>(6); }
  const Names* f3() const { return GetPointer<const Names*>(8); }
  const Names* f4() const { return GetPointer<const Names*>(10); }
  const Names* f5() const { return GetPointer<const Names*>(12); }
  const Names* f6() const { return GetPointer<const Names*>(14); }
};

// every field is fetched, then all are checked: pins that the all-present path survives the cap
// with this header's single-level `GetPointer` (a claim about this header, not the library's)
int fetched_then_validated_bad(const std::vector<uint8_t>& bytes) {
  const Wide* w = flatbuffers::GetRoot<Wide>(bytes.data());
  auto a = w->f1();
  auto b = w->f2();
  auto c = w->f3();
  auto d = w->f4();
  auto e = w->f5();
  auto f = w->f6();
  if (!a || !b || !c || !d || !e || !f) {
    return -1;
  }
  int* p = nullptr;
  return a->count + *p;
}

// found absent, then called again: still absent
int absent_then_recalled_bad(const std::vector<uint8_t>& bytes) {
  const Item* item = item_of(bytes);
  if (item->names()) {
    return 0;
  }
  return item->names()->count;
}

void rewrite(Item* item);

// an unknown call may have rewritten the buffer
double unknown_call_between_bad(std::vector<uint8_t>& bytes) {
  Item* item = flatbuffers::GetMutableRoot<Item>(bytes.data());
  if (!item->pose()) {
    return 0.0;
  }
  rewrite(item);
  return item->pose()->x;
}

bool has_names(const Item* item) { return item->names() != nullptr; }

void sink(bool b);

// a callee looked at the field, the caller uses it without a check
int callee_looked_then_unchecked_bad(const std::vector<uint8_t>& bytes) {
  const Item* item = item_of(bytes);
  sink(has_names(item));
  return item->names()->count;
}

// checked on one branch only: when `flag` is false the getter is used without a check
int checked_on_one_branch_bad(const std::vector<uint8_t>& bytes, bool flag) {
  const Item* item = item_of(bytes);
  if (flag) {
    if (!item->names()) {
      return 0;
    }
  }
  return item->names()->count;
}

// A value of the caller that is 0 on the path where a field is absent, such as a flag that is false
// or an element checked to be 0, leaves the issues on that path reported.
struct Owner {
  bool preallocate_;
  const Item* item_;

  int flag_false_then_unchecked_getter_bad() const {
    if (!preallocate_) {
      return item_->names()->count;
    }
    return 0;
  }

  int flag_true_then_unchecked_getter_bad() const {
    if (preallocate_) {
      return item_->names()->count;
    }
    return 0;
  }

  // the bug is not in the getter but on the path where its field is absent
  void flag_false_absent_then_other_null_bad() const {
    if (!preallocate_ && !item_->names()) {
      int* p = nullptr;
      *p = 1;
    }
  }
};

int element_zero_then_unchecked_getter_bad(const Item* item,
                                           const std::vector<long>& entry) {
  if (entry[3] != 0) {
    return 0;
  }
  return item->names()->count;
}

int element_seven_then_unchecked_getter_bad(const Item* item,
                                            const std::vector<long>& entry) {
  if (entry[3] != 7) {
    return 0;
  }
  return item->names()->count;
}

// Known false positive: the second call to `child()` reads the offset of the child table again,
// which is not kept, so it returns another table, and its `names()` is not related to the first.
int FP_nested_recalled_ok(const std::vector<uint8_t>& bytes) {
  const Item* item = item_of(bytes);
  if (item->child() && item->child()->names()) {
    return item->child()->names()->count;
  }
  return 0;
}

struct Rec {
  std::vector<int> big;
  const Item* item_;
};

// a copy that is only read stays an unnecessary copy when a getter is called on what it points to
int copy_then_getter_bad(const Rec& r) {
  Rec c = r;
  return (c.item_->names() ? 1 : 0) + (int)c.big.size();
}

int copy_then_scalar_getter_bad(const Rec& r) {
  Rec c = r;
  return c.item_->id() + (int)c.big.size();
}

int copied_vector_of_tables_bad(const std::vector<const Item*>& v) {
  std::vector<const Item*> c = v;
  int n = 0;
  for (size_t i = 0; i < c.size(); i++) {
    n += c[i]->id();
  }
  return n;
}

void erase_pose_slot(uint8_t* vtable) { flatbuffers::WriteScalar<uint16_t>(vtable + 4, 0); }

// Known false negative: the vtable was obtained before the check and is rewritten after it, so the
// field is gone. Only a call to GetVTable() makes the next getter see a new vtable, and no call
// happens in between.
double FN_vtable_obtained_before_check_bad(std::vector<uint8_t>& bytes) {
  Item* item = flatbuffers::GetMutableRoot<Item>(bytes.data());
  uint8_t* vtable = item->mutable_vtable();
  if (!item->pose()) {
    return 0.0;
  }
  erase_pose_slot(vtable);
  return item->pose()->x;
}

// Known false negative: two tables can share a vtable, so clearing the slot through one takes the
// field out of the other. GetVTable() renews only the vtable of the table it is called on.
double FN_vtable_shared_with_other_table_bad(std::vector<uint8_t>& bytes) {
  Item* item = flatbuffers::GetMutableRoot<Item>(bytes.data());
  Item* other = reinterpret_cast<Item*>(bytes.data() + 20);
  if (item == other || !item->pose()) {
    return 0.0;
  }
  other->erase_pose();
  return item->pose()->x;
}

// Known false negative: the bytes of the vtable are overwritten through the buffer itself, not
// through the table, so the analysis does not see that the field can be gone. With the root at 12
// and the vtable at 4, the slot of the first field is at bytes 8 and 9.
double FN_checked_then_buffer_overwritten_bad(std::vector<uint8_t>& bytes) {
  Item* item = flatbuffers::GetMutableRoot<Item>(bytes.data());
  if (!item->pose()) {
    return 0.0;
  }
  bytes[8] = 0;
  bytes[9] = 0;
  return item->pose()->x;
}

} // namespace flatbuffers_field_offset
