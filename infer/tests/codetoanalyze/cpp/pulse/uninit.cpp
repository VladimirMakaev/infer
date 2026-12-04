/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <atomic>
#include <functional>
#include <string>
#include <utility>

void get_closure(std::function<int()> closure);

namespace indexed_store_field_initialization {

struct Vec3 {
  float x, y, z;
  Vec3() {}
  Vec3(const Vec3& other) : x(other.x), y(other.y), z(other.z) {}
  float& operator[](unsigned index) {
    return reinterpret_cast<float*>(this)[index];
  }
};

float loop_write_ok() {
  Vec3 v;
  for (unsigned i = 0; i < 3; ++i) {
    v[i] = static_cast<float>(i + 1);
  }
  Vec3 copy(v);
  copy.x += 1;
  return copy.x + copy.y + copy.z;
}

float constant_index_ok() {
  Vec3 v;
  v[0] = 1;
  v[1] = 2;
  v[2] = 3;
  Vec3 copy(v);
  copy.x += 1;
  return copy.x + copy.y + copy.z;
}

float named_fields_ok() {
  Vec3 v;
  v.x = 1;
  v.y = 2;
  v.z = 3;
  Vec3 copy(v);
  copy.x += 1;
  return copy.x + copy.y + copy.z;
}

float array_loop_ok() {
  float values[3];
  for (unsigned i = 0; i < 3; ++i) {
    values[i] = static_cast<float>(i + 1);
  }
  return values[0] + values[1] + values[2];
}

void init_scalar(float* p) { p[0] = 42; }

float scalar_by_address_ok() {
  float value;
  init_scalar(&value);
  return value;
}

float partial_index_write_bad() {
  Vec3 v;
  v[0] = 1;
  return v.y;
}

float partial_index_write_z_bad() {
  Vec3 v;
  v[0] = 1;
  v[1] = 2;
  return v.z;
}

float symbolic_index_bad(unsigned i) {
  Vec3 v;
  v[i] = 1;
  return v.x;
}

float named_partial_bad() {
  Vec3 v;
  v.x = 1;
  v.y = 2;
  Vec3 copy(v);
  copy.x += 1;
  return copy.z;
}

float uninitialized_bad() {
  Vec3 v;
  v[0] = 1;
  v[1] = 2;
  Vec3 copy(v);
  copy.x += 1;
  return copy.z;
}

float homog_oob() {
  Vec3 v;
  auto* p = reinterpret_cast<float*>(&v);
  p[7] = 1;
  return v.x;
}

// The separate direct-dereference initialization gap is pinned as silent here.
float FN_star_cast_read_z() {
  Vec3 v;
  *reinterpret_cast<float*>(&v) = 1;
  return v.z;
}

struct Mixed {
  int a;
  float b;
  Mixed() {}
};

float FP_mixed_cast() {
  Mixed v;
  reinterpret_cast<float*>(&v)[1] = 2;
  return v.b;
}

struct Nested {
  Vec3 inner;
  float w;
  Nested() {}
};

float FP_nest_cast() {
  Nested v;
  auto* p = reinterpret_cast<float*>(&v);
  p[0] = 1;
  p[1] = 2;
  p[2] = 3;
  p[3] = 4;
  return v.w;
}

float FP_char_offset() {
  Vec3 v;
  auto* bytes = reinterpret_cast<char*>(&v);
  *reinterpret_cast<float*>(bytes + sizeof(float)) = 2;
  return v.y;
}

float FP_fieldptr_offset() {
  Vec3 v;
  float* p = &v.x;
  p[1] = 2;
  return v.y;
}

// The first field shares the record's address, so indexing from it names the
// fields in order.
float first_field_subscript_ok() {
  Vec3 v;
  (&v.x)[1] = 2;
  return v.y;
}

float first_field_subscript_unwritten_bad() {
  Vec3 v;
  (&v.x)[1] = 2;
  return v.z;
}

// Another field's address is not the record's: this writes y, not x.
float other_field_subscript_bad() {
  Vec3 v;
  (&v.y)[0] = 2;
  return v.x;
}

// Same scalar types alone do not prove dense member layout.
struct Padded {
  float x;
  alignas(16) float y;
  float z;
  Padded() {}
};

static_assert(__builtin_offsetof(Padded, y) != sizeof(float));

float padded_member_uninitialized_bad() {
  Padded v;
  v.x = 1;
  reinterpret_cast<float*>(&v)[1] = 2;
  return v.y;
}

struct PackedBits {
  unsigned x : 1;
  unsigned y : 1;
  unsigned z : 1;
  PackedBits() {}
};

static_assert(sizeof(PackedBits) < 3 * sizeof(unsigned));

unsigned bitfield_layout_bad() {
  PackedBits v;
  v.x = 1;
  reinterpret_cast<unsigned*>(&v)[1] = 2;
  return v.y;
}

struct VirtualFields {
  float x, y, z;
  VirtualFields() {}
  virtual void touch() {}
};

float virtual_layout_bad() {
  VirtualFields v;
  reinterpret_cast<float*>(&v)[0] = 2;
  return v.x;
}

typedef float AlignedFloat __attribute__((aligned(16)));
typedef AlignedFloat ChainedAlignedFloat;

struct AlignedTypedefFields {
  ChainedAlignedFloat x, y, z;
  AlignedTypedefFields() {}
};

static_assert(__builtin_offsetof(AlignedTypedefFields, y) != sizeof(float));

float aligned_typedef_uninitialized_bad() {
  AlignedTypedefFields v;
  v.x = 1;
  reinterpret_cast<float*>(&v)[1] = 2;
  return v.y;
}

struct UnnamedBitfield {
  unsigned x;
  unsigned : 1;
  unsigned y, z;
  UnnamedBitfield() {}
};

static_assert(__builtin_offsetof(UnnamedBitfield, y) != sizeof(unsigned));

unsigned unnamed_bitfield_uninitialized_bad() {
  UnnamedBitfield v;
  v.x = 1;
  reinterpret_cast<unsigned*>(&v)[1] = 2;
  return v.y;
}

struct IntPair {
  int x, y;
  IntPair() {}
};

int integer_fields_ok() {
  IntPair v;
  auto* p = reinterpret_cast<int*>(&v);
  p[0] = 1;
  p[1] = 2;
  return v.y;
}

struct PointerPair {
  int *left, *right;
  PointerPair() {}
};

bool pointer_fields_ok(int* left, int* right) {
  PointerPair v;
  auto* p = reinterpret_cast<int**>(&v);
  p[0] = left;
  p[1] = right;
  return v.right != nullptr;
}

struct Vec4 {
  float x, y, z, w;
  Vec4() {}
  float& operator[](unsigned i) { return reinterpret_cast<float*>(this)[i]; }
};

// Separate loop-analysis cliff: this form currently has no normal Pulse post.
float FN_four_component_loop_partial_bad() {
  Vec4 v;
  for (unsigned i = 0; i < 4; ++i) {
    if (i < 3) {
      v[i] = static_cast<float>(i + 1);
    }
  }
  return v.w;
}

float four_component_constant_ok() {
  Vec4 v;
  v[0] = 1;
  v[1] = 2;
  v[2] = 3;
  v[3] = 4;
  return v.w;
}

float four_component_partial_bad() {
  Vec4 v;
  for (unsigned i = 0; i < 3; ++i) {
    v[i] = static_cast<float>(i + 1);
  }
  return v.w;
}

struct Short3 {
  unsigned short x, y, z;
  Short3() {}
  unsigned short& byte_reference() {
    auto* bytes = reinterpret_cast<unsigned char*>(this);
    return *reinterpret_cast<unsigned short*>(&bytes[sizeof(unsigned short)]);
  }
};

// Byte subscript 2 addresses y, not ordinal field z. A returned-reference proof
// must retain the original subscript type rather than infer it from the store.
unsigned short returned_byte_view_keeps_uninitialized_z_bad() {
  Short3 v;
  v.byte_reference() = 7;
  return v.z;
}

struct ConditionalReference {
  float x, y, z;
  ConditionalReference() {}
  float& select(unsigned index, bool next) {
    return next ? reinterpret_cast<float*>(this)[index + 1]
                : reinterpret_cast<float*>(this)[index];
  }
};

float conditional_return_keeps_uninitialized_z_bad(bool next) {
  ConditionalReference v;
  v.select(0, next) = 1;
  return v.z;
}

void initialize_loop_via_returned_reference(Vec3& v) {
  // Materialize named field addresses without reading their uninitialized values.
  // Keeping the record as a formal also retains the three index edges in the summary.
  float* x = &v.x;
  float* y = &v.y;
  float* z = &v.z;
  for (unsigned i = 0; i < 3; ++i) {
    v[i] = static_cast<float>(i + 1);
  }
  (void)x;
  (void)y;
  (void)z;
}

float returned_reference_loop_in_callee_ok() {
  Vec3 v;
  initialize_loop_via_returned_reference(v);
  return v.x + v.y + v.z;
}

// The callee never names the fields, so the indexed stores must create them for
// the caller to see them initialized.
void initialize_unnamed_fields(Vec3& v) {
  v[0] = 1;
  v[1] = 2;
  v[2] = 3;
}

float unnamed_fields_in_callee_ok() {
  Vec3 v;
  initialize_unnamed_fields(v);
  return v.x + v.y + v.z;
}

void initialize_unnamed_xy(Vec3& v) {
  v[0] = 1;
  v[1] = 2;
}

float unnamed_xy_in_callee_bad() {
  Vec3 v;
  initialize_unnamed_xy(v);
  return v.z;
}

// Accessors indexing from the address of the first field.
struct FirstFieldVec3 {
  float x, y, z;
  FirstFieldVec3() = default;
  FirstFieldVec3(float a, float b, float c) {
    at(0) = a;
    at(1) = b;
    at(2) = c;
  }
  FirstFieldVec3(float a, float b) {
    at(0) = a;
    at(1) = b;
  }
  FirstFieldVec3& operator=(const FirstFieldVec3&) = default;
  float& at(int i) { return (&x)[i]; }
  float& from_y(int i) { return (&y)[i]; }
};

float first_field_accessor_ok() {
  FirstFieldVec3 v;
  v.at(0) = 1;
  v.at(1) = 2;
  v.at(2) = 3;
  return v.x + v.y + v.z;
}

void assign_first_field_ctor_ok(FirstFieldVec3& out,
                                float a,
                                float b,
                                float c) {
  out = FirstFieldVec3(a, b, c);
}

float read_first_field_ctor_ok(float a, float b, float c) {
  FirstFieldVec3 v(a, b, c);
  return v.x + v.y + v.z;
}

float partial_first_field_ctor_bad(float a, float b) {
  FirstFieldVec3 v(a, b);
  return v.z;
}

float first_field_symbolic_index_bad(int i) {
  FirstFieldVec3 v;
  v.at(i) = 1;
  return v.x;
}

float other_field_accessor_bad() {
  FirstFieldVec3 v;
  v.from_y(0) = 1;
  return v.x;
}

template <class T>
struct FirstFieldTVec3 {
  T x, y, z;
  FirstFieldTVec3() = default;
  FirstFieldTVec3(T a, T b, T c) {
    at(0) = a;
    at(1) = b;
    at(2) = c;
  }
  FirstFieldTVec3& operator=(const FirstFieldTVec3&) = default;
  T& at(int i) { return (&x)[i]; }
};

void assign_template_first_field_ctor_ok(FirstFieldTVec3<float>& out,
                                         float a,
                                         float b,
                                         float c) {
  out = FirstFieldTVec3<float>(a, b, c);
}

float template_first_field_unwritten_bad(float a) {
  FirstFieldTVec3<float> v;
  v.at(0) = a;
  return v.y;
}

struct FirstFieldSubscriptVec3 {
  float x, y, z;
  FirstFieldSubscriptVec3(float a, float b, float c) {
    (&x)[0] = a;
    (&x)[1] = b;
    (&x)[2] = c;
  }
};

float read_first_field_subscript_ctor_ok(float a, float b, float c) {
  FirstFieldSubscriptVec3 v(a, b, c);
  return v.x + v.y + v.z;
}

// An address comparison can equate the two index-zero views of one record. Each
// accessor's proof names its own base, so the store is still recognized.
struct Pair {
  int x, y;
  int& field(int i) { return (&x)[i]; }
  int& cast(int i) { return reinterpret_cast<int*>(this)[i]; }
};

int compare_first_then_cast_ok() {
  Pair p;
  if (&p.field(0) != &p.cast(0)) {
    return 42;
  }
  p.cast(0) = 1;
  return p.x;
}

int compare_cast_then_first_ok() {
  Pair p;
  if (&p.cast(0) != &p.field(0)) {
    return 42;
  }
  p.field(0) = 1;
  return p.x;
}

// A character may be copied while indeterminate, so storing one through a view
// does not show that the field holds a value, and reading it as an int is
// undefined.
struct Bytes {
  unsigned char x, y;
  unsigned char& field(int i) { return (&x)[i]; }
  unsigned char& cast(int i) {
    return reinterpret_cast<unsigned char*>(this)[i];
  }
};

int promote_indeterminate_bad() {
  unsigned char source;
  Bytes b;
  b.field(0) = source;
  return b.x;
}

// Copying an indeterminate character is defined, but Pulse reports it.
void FP_write_indeterminate_byte(Bytes& b) {
  unsigned char source;
  b.cast(0) = source;
}

int promote_indeterminate_in_callee_bad() {
  Bytes b;
  FP_write_indeterminate_byte(b);
  return b.x;
}

// Hence character stores through the first field are not recognized at all.
int FP_byte_first_field_accessor() {
  Bytes b;
  b.field(0) = 1;
  return b.x;
}

// Fields under different access control have no fixed relative order, so an
// index past the first field names none of them.
class MixedAccess {
 public:
  int x;
  int& at(int i) { return (&x)[i]; }
  int read_y() const { return y; }

 private:
  int y;
};

int mixed_access_unwritten_bad() {
  MixedAccess m;
  m.at(0) = 0;
  m.at(1) = 1;
  return m.read_y();
}

// An address keeps a bounded number of edges (--pulse-recency-limit), so a
// recognized store must not add one that drops another field's state: y is
// never written.
struct Wide {
  int x;
  int f01, f02, f03, f04, f05, f06, f07, f08, f09, f10;
  int f11, f12, f13, f14, f15, f16, f17, f18, f19, f20;
  int f21, f22, f23, f24, f25, f26, f27, f28, f29, f30;
  int f31, y, f33, f34, f35, f36, f37, f38, f39, f40;
  int f41, f42, f43, f44, f45, f46, f47, f48, f49, f50;
  int f51, f52, f53, f54, f55, f56, f57, f58, f59, f60;
  int f61, f62, f63;
  void initialize_x() { reinterpret_cast<int*>(this)[0] = 1; }
};

int wide_direct_keeps_y_bad() {
  Wide p;
  p.f01 = 1;
  p.f02 = 1;
  p.f03 = 1;
  p.f04 = 1;
  p.f05 = 1;
  p.f06 = 1;
  p.f07 = 1;
  p.f08 = 1;
  p.f09 = 1;
  p.f10 = 1;
  p.f11 = 1;
  p.f12 = 1;
  p.f13 = 1;
  p.f14 = 1;
  p.f15 = 1;
  p.f16 = 1;
  p.f17 = 1;
  p.f18 = 1;
  p.f19 = 1;
  p.f20 = 1;
  p.f21 = 1;
  p.f22 = 1;
  p.f23 = 1;
  p.f24 = 1;
  p.f25 = 1;
  p.f26 = 1;
  p.f27 = 1;
  p.f28 = 1;
  p.f29 = 1;
  p.f30 = 1;
  reinterpret_cast<int*>(&p)[0] = 1;
  return p.y;
}

int wide_callee_keeps_y_bad() {
  Wide p;
  p.f01 = 1;
  p.f02 = 1;
  p.f03 = 1;
  p.f04 = 1;
  p.f05 = 1;
  p.f06 = 1;
  p.f07 = 1;
  p.f08 = 1;
  p.f09 = 1;
  p.f10 = 1;
  p.f11 = 1;
  p.f12 = 1;
  p.f13 = 1;
  p.f14 = 1;
  p.f15 = 1;
  p.f16 = 1;
  p.f17 = 1;
  p.f18 = 1;
  p.f19 = 1;
  p.f20 = 1;
  p.f21 = 1;
  p.f22 = 1;
  p.f23 = 1;
  p.f24 = 1;
  p.f25 = 1;
  p.f26 = 1;
  p.f27 = 1;
  p.f28 = 1;
  p.f29 = 1;
  p.initialize_x();
  return p.y;
}

} // namespace indexed_store_field_initialization

enum my_enum {
  my_enum_1 = 0,
  my_enum_2 = 1,
};

extern my_enum get_my_enum();

class Uninit {
  void closure_call_ok() {
    auto closure = [this]() { return 5; };
    get_closure(closure);
  }

  class MyClass {
   public:
    int i;
    int j;

    MyClass() {}
    MyClass(int x, int y) : i(x), j(y) {}
  };

  void init_by_store(MyClass* x) {
    MyClass y{3, 5};
    reinterpret_cast<std::atomic<MyClass>*>(x)->store(
        y, std::memory_order_release);
  }

  void call_init_by_store_ok() {
    MyClass x;
    init_by_store(&x);
    int y = x.i;
  }

  MyClass get_MyClass() {
    switch (get_my_enum()) {
      case (my_enum_1):
        return MyClass{1, 2};
        break;
      case (my_enum_2):
        return MyClass{1, 2};
        break;
    }
  }

  void call_get_MyClass_ok() { int x = get_MyClass().i; }

  MyClass get_MyClass_param(my_enum my_enum) {
    switch (my_enum) {
      case (my_enum_1):
        return MyClass{1, 2};
        break;
      case (my_enum_2):
        return MyClass{1, 2};
        break;
    }
  }

  void call_get_MyClass_param_ok(my_enum my_enum) {
    int x = get_MyClass_param(my_enum).i;
  }

  MyClass get_MyClass_infeasible_default() {
    switch (get_my_enum()) {
      case (my_enum_1):
        return MyClass{1, 2};
        break;
      case (my_enum_2):
        return MyClass{1, 2};
        break;
      default:
        // infeasible
        break;
    }
  }

  void call_get_MyClass_infeasible_default_ok() {
    int x = get_MyClass_infeasible_default().i;
  }

#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wreturn-type"
  MyClass get_MyClass_feasible_default() {
    switch (get_my_enum()) {
      case (my_enum_1):
        return MyClass{1, 2};
        break;
      default:
        // feasible
        break;
    }
  }
#pragma clang diagnostic pop

  void call_get_MyClass_feasible_default_bad() {
    int x = get_MyClass_feasible_default().i;
  }

  std::function<MyClass()> unknown;

  MyClass havoc_return_param() { return unknown(); }

  int call_havoc_return_param_ok() {
    MyClass x = havoc_return_param();
    return x.i;
  }
};

class Uninit2 {
 public:
  int f1;
  int f2;

  Uninit2() {}

  void may_read_f1_empty(std::string s) {
    if (s.empty()) {
      int x = f1;
    }
  }

  void not_read_f1_ok() {
    Uninit2 o;
    o.may_read_f1_empty("non empty string");
  }

  void read_f1_bad() {
    Uninit2 o;
    o.may_read_f1_empty(std::string());
  }

  void may_read_f2_length(std::string s) {
    if (s.length() == 0) {
      int x = f2;
    }
  }

  void not_read_f2_ok() {
    Uninit2 o;
    o.may_read_f2_length("non empty string");
  }

  void read_f2_bad() {
    Uninit2 o;
    o.may_read_f2_length("");
  }
};

void unknown_call_lambda(std::function<void()> f);

int init_by_capture_good() {
  int x;
  unknown_call_lambda([&]() { x = 42; });
  return x;
}

void init_param(int* p) { p[0] = 42; }

int init_in_callee_ok() {
  int x;
  init_param(&x);
  return x;
}

class Nested {
 public:
  int i;
  Uninit2 mc;
};

void unknown_init_nested(Nested& x);

int read_nested(Nested& x) {
  unknown_init_nested(x);
  return x.mc.f1;
}

int call_read_nested_ok() {
  Nested x;
  return read_nested(x);
}

class Uninit3 {
 public:
  int f1;
  int f2;
};

class Uninit4 {
  Uninit3& uninit3_;
  int x;

 public:
  Uninit4(Uninit3& uninit3) : uninit3_{uninit3} { Uninit3 dummy = uninit3_; }
};

void construct_unint4_ok(Uninit3 uninit3) { Uninit4 uninit4(uninit3); }

int dummy_func(int);

void comma_operator_ok() {
  int i, j;
  i = ({ dummy_func(42); }), j = ({ dummy_func(i); });
}

class UninitUserProvided {
 private:
  int p;

 public:
  int x;
  int y = 42;

  UninitUserProvided() {}
};

int uninit_user_provided_bad() {
  UninitUserProvided a{};
  return a.x;
}

class UninitDefault {
 private:
  int p;

 public:
  int x;
  int y = 42;

  UninitDefault() = default;
};

int uninit_default_ok() {
  UninitDefault a{}; // a.x is initialized by the value-initialization rule.
  return a.x;
}

struct PartialStruct {
  int a;
  float b;
  int c;
};

void take_struct_by_value(PartialStruct s);

// copying a partially initialized struct is not a read of its fields
void pass_partially_initialized_by_value_ok() {
  PartialStruct s;
  s.b = 1.0f;
  take_struct_by_value(s);
}

void assign_partially_initialized_ok(PartialStruct& out) {
  PartialStruct s;
  s.c = 2;
  out = s;
}

int read_uninitialized_field_of_copy_bad() {
  PartialStruct s;
  s.b = 1.0f;
  PartialStruct t = s;
  return t.a;
}

float read_initialized_field_of_copy_ok() {
  PartialStruct s;
  s.b = 1.0f;
  PartialStruct t = s;
  return t.b;
}

int read_uninitialized_field_after_move_bad() {
  PartialStruct s;
  s.b = 1.0f;
  PartialStruct t = std::move(s);
  return t.c;
}

int read_uninitialized_field_after_assign_bad() {
  PartialStruct t{1, 2.0f, 3};
  assign_partially_initialized_ok(t);
  return t.a;
}

int read_initialized_field_after_assign_ok() {
  PartialStruct t;
  assign_partially_initialized_ok(t);
  return t.c;
}

struct PartialBase {
  int x;
  int y;
};

struct PartialDerived : PartialBase {
  PartialStruct inner;
  int z;
};

int read_uninitialized_nested_field_of_copy_bad() {
  PartialDerived d;
  d.inner.b = 1.0f;
  PartialDerived e = d;
  return e.inner.a;
}

int read_uninitialized_base_field_of_copy_bad() {
  PartialDerived d;
  d.x = 1;
  PartialDerived e;
  e = d;
  return e.y;
}

PartialStruct copy_struct(const PartialStruct& s) { return s; }

// the copy made by the callee does not tell the caller which fields it left
// uninitialized
int FN_read_uninitialized_field_of_copy_in_callee_bad() {
  PartialStruct s;
  s.b = 1.0f;
  PartialStruct t = copy_struct(s);
  return t.a;
}

struct PartialWithString {
  int a;
  std::string s;
  int c;
};

void take_with_string_by_value(PartialWithString s);

// the same for the member-wise copies of classes that are not trivially
// copyable
void pass_partially_initialized_with_string_by_value_ok() {
  PartialWithString s;
  s.c = 1;
  take_with_string_by_value(s);
  s.c = 2;
}

void assign_partially_initialized_with_string_ok(PartialWithString& out) {
  PartialWithString s;
  s.c = 1;
  out = s;
  s.c = 2;
}

int read_uninitialized_field_of_copy_with_string_bad() {
  PartialWithString s;
  s.c = 1;
  PartialWithString t = s;
  t.c = 2;
  return t.a;
}

int read_initialized_field_of_copy_with_string_ok() {
  PartialWithString s;
  s.c = 1;
  PartialWithString t = s;
  s.c = 2;
  return t.c;
}

int read_uninitialized_field_after_move_with_string_bad() {
  PartialWithString s;
  s.c = 1;
  PartialWithString t = std::move(s);
  return t.a;
}

int read_uninitialized_field_after_assign_with_string_bad() {
  PartialWithString t;
  t.a = 1;
  t.c = 2;
  assign_partially_initialized_with_string_ok(t);
  return t.a;
}

template <typename T>
struct PartialTemplate {
  T a;
  std::string s;
};

int read_uninitialized_field_of_template_copy_bad() {
  PartialTemplate<int> s;
  PartialTemplate<int> t = s;
  t.s = "x";
  return t.a;
}

struct PartialBaseWithString {
  int x;
  std::string s;
};

struct PartialDerivedWithString : PartialBaseWithString {
  PartialWithString inner;
  int z;
};

int read_initialized_field_of_derived_copy_with_string_ok() {
  PartialDerivedWithString d;
  d.z = 1;
  PartialDerivedWithString e = d;
  d.z = 2;
  return e.z;
}

int read_uninitialized_base_field_of_copy_with_string_bad() {
  PartialDerivedWithString d;
  d.z = 1;
  PartialDerivedWithString e = d;
  e.z = 2;
  return e.x;
}

int read_uninitialized_nested_field_of_assign_with_string_bad() {
  PartialDerivedWithString d;
  d.inner.c = 1;
  PartialDerivedWithString e;
  e.inner.a = 1;
  e = d;
  e.z = 2;
  return e.inner.a;
}

struct UserCopied {
  int x;
  std::string s;
  UserCopied() {}
  UserCopied(const UserCopied& other) : x(other.x), s(other.s) {}
};

void take_user_copied_by_value(UserCopied u);

// the reads of user-written copy constructors are still checked
void pass_user_copied_by_value_bad() {
  UserCopied u;
  take_user_copied_by_value(u);
  u.x = 1;
}

struct HasUserCopiedField {
  UserCopied u;
  int y;
};

void take_has_user_copied_field_by_value(HasUserCopiedField h);

void pass_user_copied_field_by_value_bad() {
  HasUserCopiedField h;
  h.y = 1;
  take_has_user_copied_field_by_value(h);
  h.y = 2;
}

struct ResetOnCopy {
  int x;
  std::string s;
  ResetOnCopy() {}
  ResetOnCopy(const ResetOnCopy& other) : x(0), s(other.s) {}
};

struct HasResetOnCopyField {
  ResetOnCopy r;
  std::string t;
};

int read_field_reset_by_user_copy_ok() {
  HasResetOnCopyField h;
  HasResetOnCopyField g = h;
  h.t = "x";
  return g.r.x;
}

struct ResetOnCopyWithDefaultArg {
  int x;
  std::string s;
  ResetOnCopyWithDefaultArg() {}
  ResetOnCopyWithDefaultArg(const ResetOnCopyWithDefaultArg& other, int = 0)
      : x(0), s(other.s) {}
};

struct HasResetOnCopyWithDefaultArgField {
  ResetOnCopyWithDefaultArg r;
  std::string t;
};

int read_field_reset_by_user_copy_with_default_arg_ok() {
  HasResetOnCopyWithDefaultArgField h;
  HasResetOnCopyWithDefaultArgField g = h;
  h.t = "x";
  return g.r.x;
}

struct DefaultedCopy {
  int x;
  std::string s;
  DefaultedCopy() {}
  DefaultedCopy(const DefaultedCopy&) = default;
};

void take_defaulted_copy_by_value(DefaultedCopy d);

// explicitly defaulted copy constructors are checked like user-written ones
void FP_pass_defaulted_copy_by_value_ok() {
  DefaultedCopy d;
  take_defaulted_copy_by_value(d);
  d.x = 1;
}

struct InitializedElsewhere {
  InitializedElsewhere(); // no definition: the call is unknown
  int* get() { return p; }
  int a{0};
  int* p{nullptr};
};

struct HasInitializedElsewhereField {
  int b{};
  InitializedElsewhere f;
  int* q{};
  HasInitializedElsewhereField() { q = f.get(); }
};

void read_field_in_callee_after_unknown_constructor_ok() {
  HasInitializedElsewhereField h;
}

struct LeavesFieldUninitialized {
  LeavesFieldUninitialized() {}
  int* get() { return p; }
  int a;
  int* p;
};

void unknown_init_leaves_field_uninitialized(LeavesFieldUninitialized& x);

struct HasFieldInitializedByUnknownCall {
  int b{};
  LeavesFieldUninitialized f;
  int* q{};
  HasFieldInitializedByUnknownCall() {
    unknown_init_leaves_field_uninitialized(f);
    q = f.get();
  }
};

void read_field_in_callee_after_unknown_call_ok() {
  HasFieldInitializedByUnknownCall h;
}

struct HasUninitializedField {
  int b{};
  LeavesFieldUninitialized f;
  int* q{};
  HasUninitializedField() { q = f.get(); }
};

void read_field_in_callee_after_known_constructor_bad() {
  HasUninitializedField h;
}

struct PointsToUninitialized {
  int b{};
  LeavesFieldUninitialized* ptr{nullptr};
  int c{};
};

void unknown_touch(PointsToUninitialized& x);

int* read_pointee_field(PointsToUninitialized& x) { return x.ptr->get(); }

void read_pointee_in_callee_after_unknown_call_bad() {
  PointsToUninitialized x;
  unknown_touch(x);
  LeavesFieldUninitialized l;
  x.ptr = &l;
  int* p = read_pointee_field(x);
}

void reset_to_uninitialized(LeavesFieldUninitialized& x) {
  LeavesFieldUninitialized t;
  x = t;
}

void read_in_callee_after_unknown_call_then_reset_bad() {
  LeavesFieldUninitialized x;
  unknown_init_leaves_field_uninitialized(x);
  reset_to_uninitialized(x);
  int* p = x.get();
}

void read_in_callee_after_unknown_call_then_assign_bad() {
  LeavesFieldUninitialized x;
  unknown_init_leaves_field_uninitialized(x);
  LeavesFieldUninitialized t;
  x = t;
  int* p = x.get();
}

// Two locals of the same name declared on one line, in sibling scopes. They are
// different variables, and the second one is never initialised.
void uninit_same_line_same_name_bad() {
  { int x = dummy_func(0); dummy_func(x); } { int x; dummy_func(x); }
}

// The same shape with the declarations on separate lines, which always worked.
void uninit_diff_line_same_name_bad() {
  { int y = dummy_func(0); dummy_func(y); }
  {
    int y;
    dummy_func(y);
  }
}

// Both initialised: nothing to report on either.
void uninit_same_line_same_name_ok() {
  { int z = dummy_func(0); dummy_func(z); } { int z = dummy_func(0); dummy_func(z); }
}
