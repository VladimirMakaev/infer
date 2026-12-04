/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#define NESTED_POINTERS(outer_value)                                             \
  do {                                                                         \
    int* item = outer_value;                                                   \
    { int* item = &value; *item = 1; }                                          \
    *item = 2;                                                                 \
  } while (false)

void macro_null_outer_bad() {
  int value = 0;
  NESTED_POINTERS(nullptr); // The inner non-null pointer must not replace it.
}

void ordinary_null_outer_bad() {
  int value = 0;
  int* item = nullptr;
  { int* item = &value; *item = 1; }
  *item = 2;
}

void independent_null_bad() {
  int* item = nullptr;
  *item = 2;
}

void macro_initialized_pointer_ok() {
  int value = 0;
  NESTED_POINTERS(&value);
}

// The first token of these declarations is spelled outside the source files (a predefined macro,
// a token paste), but the locals still share the coordinates of their expansion.
#define TYPED_POINTERS(TYPE)                                                   \
  do {                                                                         \
    TYPE* item = nullptr;                                                      \
    { TYPE* item = &live; *item = 1; }                                         \
    *item = 2;                                                                 \
  } while (false)

#define PASTE(a, b) a##b

void builtin_type_null_outer_bad() {
  int live = 0;
  TYPED_POINTERS(__INT32_TYPE__);
}

void pasted_type_null_outer_bad() {
  int live = 0;
  TYPED_POINTERS(PASTE(i, nt));
}

void source_type_null_outer_bad() {
  int live = 0;
  TYPED_POINTERS(int);
}

// A local of the lambda must not replace the macro local that the lambda captures.
#define CAPTURED_SHADOW(OUTER)                                                 \
  int* item = OUTER;                                                           \
  auto read = [item] {                                                         \
    { int live = 0; int* item = &live; *item = 1; }                            \
    return *item;                                                              \
  };                                                                           \
  return read()

int lambda_shadow_null_capture_bad() { CAPTURED_SHADOW(nullptr); }

int lambda_shadow_valid_capture_ok() {
  int value = 0;
  CAPTURED_SHADOW(&value);
}

// A namespace-scope lambda: the exporter repeats its body (and the nested lambda's) outside the
// call operators. The nested lambda's own local must still not replace the captured one.
#define NAMESPACE_LAMBDA(INNER)                                                \
  [](int* value) {                                                             \
    int* item = value;                                                         \
    auto read = [item] {                                                       \
      { int live = 0; int* INNER = &live; *INNER = 1; }                         \
      return *item;                                                            \
    };                                                                         \
    return read();                                                             \
  }

auto namespace_shadow_lambda = NAMESPACE_LAMBDA(item);

int namespace_lambda_shadow_null_capture_bad() { return namespace_shadow_lambda(nullptr); }

int namespace_lambda_shadow_valid_capture_ok() {
  int live = 1;
  return namespace_shadow_lambda(&live);
}

auto namespace_no_shadow_lambda = NAMESPACE_LAMBDA(other);

int namespace_lambda_no_shadow_null_capture_bad() { return namespace_no_shadow_lambda(nullptr); }

// An init-capture is declared in the enclosing function, at the coordinates of the expansion:
// it must not replace the outer local, nor be replaced by the shadow after the lambda.
#define INIT_CAPTURE(OUTER, CAPTURE, INNER)                                    \
  int live = 0;                                                                \
  int* item = OUTER;                                                           \
  auto keep = [item = static_cast<int*>(CAPTURE)] { return item != nullptr; }; \
  { int* item = INNER; if (item) *item = keep(); }                             \
  *item = 2

void init_capture_null_outer_bad() { INIT_CAPTURE(nullptr, &live, nullptr); }

void init_capture_valid_outer_ok() { INIT_CAPTURE(&live, nullptr, &live); }

// The locals of a capture initializer (a GNU statement expression) belong to the enclosing
// function too.
#define CAPTURE_INITIALIZER(OUTER, CAPTURE, INNER)                             \
  int live = 0;                                                                \
  int* item = OUTER;                                                           \
  auto keep = [flag = ({ int* item = CAPTURE; item != nullptr; })] { return flag; }; \
  { int* item = INNER; if (item) *item = keep(); }                             \
  *item = 2

void capture_initializer_null_outer_bad() { CAPTURE_INITIALIZER(nullptr, &live, nullptr); }

void capture_initializer_valid_outer_ok() { CAPTURE_INITIALIZER(&live, nullptr, &live); }

// A constructor's member initializer is evaluated by the constructor, like its body.
#define SHADOWED_VALUE                                                         \
  ({                                                                           \
    int* item = nullptr;                                                       \
    { int live = 0; int* item = &live; *item = 1; }                            \
    *item;                                                                     \
  })

struct MemberInitializerNullOuterBad {
  int value;
  MemberInitializerNullOuterBad() : value(SHADOWED_VALUE) {}
};

int function_body_statement_expression_null_outer_bad() {
  int value = SHADOWED_VALUE;
  return value;
}

// A default argument is evaluated by each caller and a default member initializer by each
// constructor, but each is one definition: the init-capture of a lambda there must not be replaced
// by the lambda's own same-named locals.
int default_live = 0;

#define DEFAULT_LAMBDA(CAPTURE, FIRST, SECOND)                                 \
  [item = static_cast<int*>(CAPTURE)] {                                        \
    { int* item = FIRST; (void)item; }                                         \
    { int* item = SECOND; (void)item; }                                        \
    return *item;                                                              \
  }()

#define NO_SHADOW_LAMBDA(CAPTURE) [item = static_cast<int*>(CAPTURE)] { return *item; }()

int default_argument_null(int value = DEFAULT_LAMBDA(nullptr, &default_live, nullptr)) {
  return value;
}

int default_argument_valid(int value = DEFAULT_LAMBDA(&default_live, nullptr, &default_live)) {
  return value;
}

int default_argument_no_shadow(int value = NO_SHADOW_LAMBDA(nullptr)) { return value; }

int default_argument_null_capture_bad() { return default_argument_null(); }

int default_argument_valid_capture_ok() { return default_argument_valid(); }

int default_argument_no_shadow_null_capture_bad() { return default_argument_no_shadow(); }

template <class Tag>
struct TemplateMemberNullCaptureBad {
  int value = DEFAULT_LAMBDA(nullptr, &default_live, nullptr);
  TemplateMemberNullCaptureBad() {}
  explicit TemplateMemberNullCaptureBad(Tag) {}
};

template <class Tag>
struct TemplateMemberValidCaptureOk {
  int value = DEFAULT_LAMBDA(&default_live, nullptr, &default_live);
  TemplateMemberValidCaptureOk() {}
  explicit TemplateMemberValidCaptureOk(Tag) {}
};

template <class Tag>
struct TemplateMemberNoShadowNullCaptureBad {
  int value = NO_SHADOW_LAMBDA(nullptr);
  TemplateMemberNoShadowNullCaptureBad() {}
};

int make_template_member_null_capture() { return TemplateMemberNullCaptureBad<int>().value; }

int make_template_member_null_capture_tag() {
  return TemplateMemberNullCaptureBad<unsigned>(1u).value;
}

int make_template_member_valid_capture() {
  return TemplateMemberValidCaptureOk<int>().value +
         TemplateMemberValidCaptureOk<unsigned>(1u).value;
}

int make_template_member_no_shadow() { return TemplateMemberNoShadowNullCaptureBad<int>().value; }

// A default is also evaluated by global initializers, which must name its captures alike.
int default_global_null_capture_bad = default_argument_null();

int default_global_valid_capture_ok = default_argument_valid();

// A default evaluated by a caller expanded from the same macro must not overwrite the caller's
// same-named locals with the captures of its lambdas.
#define DEFAULT_IN_CALLER(DEFAULT, CALLER, CAPTURE, INNER, LOCAL)              \
  int DEFAULT(int value = [item = static_cast<int*>(CAPTURE),                  \
                           inner = [item = static_cast<int*>(INNER)](int arg) { \
                             return arg;                                       \
                           }(0)] { return inner; }()) {                        \
    return value;                                                              \
  }                                                                            \
  int CALLER() {                                                               \
    { int* item = &default_live; (void)item; }                                 \
    {                                                                          \
      int* item = static_cast<int*>(LOCAL);                                    \
      DEFAULT();                                                               \
      return *item;                                                            \
    }                                                                          \
  }

DEFAULT_IN_CALLER(default_in_caller_valid_captures,
                  default_in_caller_null_local_bad,
                  &default_live,
                  nullptr,
                  nullptr)

DEFAULT_IN_CALLER(default_in_caller_null_captures,
                  default_in_caller_valid_local_ok,
                  nullptr,
                  &default_live,
                  &default_live)

int default_in_caller_independent_null_bad() {
  int* item = nullptr;
  return *item;
}

// A local class that shadows another one, and classes of two inline namespaces, print the same
// names: their default member initializers must still keep distinct locals when one of them is
// evaluated while the other one's local is live. (Clang only accepts the statement expressions of
// these local classes' initializers from C++14.)
#if __cplusplus >= 201402L
#define SHADOWING_LOCAL_FIELDS(OUTER, INNER)                                   \
  struct Box {                                                                 \
    int value = ({ int* item = static_cast<int*>(OUTER); item != nullptr; });  \
  };                                                                           \
  using Outer = Box;                                                           \
  {                                                                            \
    struct Box {                                                               \
      int value = ({ int* item = static_cast<int*>(INNER); Outer{}.value + *item; }); \
    };                                                                         \
    return Box{}.value;                                                        \
  }

int shadowing_local_fields_null_inner_bad() { SHADOWING_LOCAL_FIELDS(&default_live, nullptr) }

int shadowing_local_fields_valid_inner_ok() { SHADOWING_LOCAL_FIELDS(nullptr, &default_live) }
#endif

#define INLINE_NAMESPACE_FIELDS(NAME, FIRST, SECOND)                           \
  namespace NAME {                                                             \
  inline namespace v1 {                                                        \
  struct Box {                                                                 \
    int value = [item = static_cast<int*>(FIRST)] { return item != nullptr; }(); \
  };                                                                           \
  }                                                                            \
  inline namespace v2 {                                                        \
  struct Box {                                                                 \
    int value = [item = static_cast<int*>(SECOND), first = NAME::v1::Box{}.value] { \
      return *item + first;                                                    \
    }();                                                                       \
  };                                                                           \
  }                                                                            \
  }

INLINE_NAMESPACE_FIELDS(inline_fields_null_bad, &default_live, nullptr)

INLINE_NAMESPACE_FIELDS(inline_fields_valid_ok, nullptr, &default_live)

int inline_namespace_fields_null_capture_bad() { return inline_fields_null_bad::v2::Box{}.value; }

int inline_namespace_fields_valid_capture_ok() { return inline_fields_valid_ok::v2::Box{}.value; }

int default_fields_independent_null_bad() {
  int* item = nullptr;
  return *item;
}
