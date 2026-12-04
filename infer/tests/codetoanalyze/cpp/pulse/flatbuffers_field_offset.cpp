/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>
#include <vector>

// The read path of a FlatBuffers table, as the library implements it: a table finds a field through
// its vtable, which sits at `data_ - soffset`. A getter returns null when the field is absent, so
// code checks it and calls it again; both calls must see the same field.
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

// the check happens in a callee, so the field is related through its summary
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

void erase_pose_slot(uint8_t* vtable) { flatbuffers::WriteScalar<uint16_t>(vtable + 4, 0); }

// Known false negative: the vtable was obtained before the check and is rewritten after it, so the
// field is gone. Only a call to GetVTable() renames the table, and no call happens in between.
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
// field out of the other. GetVTable() renames only the table it is called on.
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
