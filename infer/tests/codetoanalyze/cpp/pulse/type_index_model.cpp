/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// std::type_index as Infer sees it when libstdc++'s headers are not translated:
// the class keeps its layout, one `const type_info* _M_target`, and its
// constructor has no body. hash_code() is defined as in libstdc++ so that the
// stored type_info can be observed; std::type_info's own functions stay
// declared only. No standard header is included, so nothing else can supply
// them.
namespace std {
typedef __SIZE_TYPE__ size_t;

class type_info {
 public:
  virtual ~type_info();
  const char* name() const noexcept;
  size_t hash_code() const noexcept;
  bool operator==(const type_info& rhs) const noexcept;

 protected:
  const char* __name;
};

struct type_index {
  type_index(const type_info& __rhs) noexcept;
  // not a constructor of the library: an overload with the same layout
  type_index(const type_info* const* __info) noexcept;
  size_t hash_code() const noexcept { return _M_target->hash_code(); }
  const char* name() const noexcept;

 private:
  const type_info* _M_target;
};
} // namespace std

namespace type_index_model {

int null_dereference_after_construction_bad() {
  std::type_index index(typeid(int));
  int* p = nullptr;
  return *p;
}

// Known false positive: both indexes hold the address of the same type_info,
// but the bodiless constructor stays an unknown call that leaves the stored
// pointer unknown, so the two hash codes are unrelated. Storing the argument
// would make a sanitizer of the index sanitize the type_info too.
int FP_same_type_info_same_hash_ok(const std::type_info& info) {
  std::type_index a(info);
  std::type_index b(info);
  if (a.hash_code() != b.hash_code()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int copy_keeps_type_info_ok(const std::type_info& info) {
  std::type_index a(info);
  std::type_index b(a);
  if (a.hash_code() != b.hash_code()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// nothing relates the type_info objects of two types
int distinct_types_bad() {
  std::type_index a(typeid(int));
  std::type_index b(typeid(long));
  if (a.hash_code() != b.hash_code()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the constructor makes no assumption about its argument
int null_type_info_stays_null_bad() {
  const std::type_info* info = nullptr;
  std::type_index index(*info);
  return *reinterpret_cast<const int*>(info);
}

std::size_t new_index_leaked_bad(const std::type_info& info) {
  std::type_index* index = new std::type_index(info);
  return index->hash_code();
}

std::size_t new_index_deleted_ok(const std::type_info& info) {
  std::type_index* index = new std::type_index(info);
  std::size_t hash = index->hash_code();
  delete index;
  return hash;
}

// Known false negative: an overload other than the standard constructors is not
// modelled, so it stays an unknown call, which drops the allocation of the new
// index.
bool FN_pointer_overload_new_index_leaked_bad(const std::type_info* info) {
  std::type_index* index = new std::type_index(&info);
  return index != nullptr;
}

std::size_t use_after_delete_bad(const std::type_info& info) {
  std::type_index* index = new std::type_index(info);
  delete index;
  return index->hash_code();
}

struct Entry {
  std::type_index type;
  int* value;
  Entry(const std::type_info& info, int* v) : type(info), value(v) {}
};

int other_fields_kept_ok(const std::type_info& info) {
  int x = 1;
  Entry entry(info, &x);
  return *entry.value;
}

int other_fields_kept_null_bad(const std::type_info& info) {
  Entry entry(info, nullptr);
  return *entry.value;
}

} // namespace type_index_model

// a class with the same name and layout outside namespace std keeps the effects
// of its own constructor
namespace type_index_lookalike {

int* last_constructed;

struct type_index {
  type_index(const std::type_info& info) noexcept : _M_target(&info) {
    last_constructed = nullptr;
  }

 private:
  const std::type_info* _M_target;
};

int constructor_effects_kept_bad(const std::type_info& info) {
  type_index index(info);
  return *last_constructed;
}

} // namespace type_index_lookalike
