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
