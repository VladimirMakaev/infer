/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

extern void consume(int);

#define NESTED_LOCALS()                                                         \
  do {                                                                         \
    int item = 42;                                                             \
    {                                                                          \
      int item = 43;                                                           \
      consume(item);                                                           \
    }                                                                          \
    consume(item);                                                             \
  } while (false)

void macro_nested_locals_ok() { NESTED_LOCALS(); }

void ordinary_nested_locals_ok() {
  int item = 42;
  {
    int item = 43;
    consume(item);
  }
  consume(item);
}

void two_expansions_same_line_ok() { NESTED_LOCALS(); NESTED_LOCALS(); }

#define SIBLING_LOCALS()                                                        \
  do {                                                                         \
    { int item = 42; consume(item); }                                           \
    { int item = 43; consume(item); }                                           \
  } while (false)

void macro_sibling_locals_ok() { SIBLING_LOCALS(); }

#define NAMED_LOCALS(name)                                                      \
  do {                                                                         \
    int name = 42;                                                             \
    { int name = 43; consume(name); }                                           \
    consume(name);                                                             \
  } while (false)

void macro_argument_locals_ok() { NAMED_LOCALS(item); }

#define PASTED_LOCALS(prefix)                                                   \
  do {                                                                         \
    int prefix##_item = 42;                                                    \
    { int prefix##_item = 43; consume(prefix##_item); }                          \
    consume(prefix##_item);                                                    \
  } while (false)

void macro_token_pasted_locals_ok() { PASTED_LOCALS(local); }

#define WRAP_LOCALS() NESTED_LOCALS()
void nested_macro_locals_ok() { WRAP_LOCALS(); }

#define UNUSED_OUTER()                                                          \
  do {                                                                         \
    int item = 42; /* Genuine dead store: only the inner declaration is read. */ \
    { int item = 43; consume(item); }                                           \
  } while (false)

void macro_dead_outer_bad() { UNUSED_OUTER(); }

#define OVERWRITTEN_LOCAL()                                                     \
  do {                                                                         \
    int item = 42; /* Genuine dead store: overwritten before any read. */       \
    item = 43;                                                                 \
    consume(item);                                                             \
  } while (false)

void macro_overwritten_local_bad() { OVERWRITTEN_LOCAL(); }

#define CAPTURED_LOCALS()                                                       \
  do {                                                                         \
    int item = 42;                                                             \
    auto outer = [&] { return item; };                                          \
    {                                                                          \
      int item = 43;                                                           \
      auto inner = [&] { return item; };                                        \
      consume(inner());                                                        \
    }                                                                          \
    consume(outer());                                                          \
  } while (false)

void macro_lambda_captures_ok() { CAPTURED_LOCALS(); }

template <int Value> void macro_template_locals_ok() { NESTED_LOCALS(); }
template void macro_template_locals_ok<1>();
template void macro_template_locals_ok<2>();

static bool* flag;

#define SAVED_FLAG(body)                                                       \
  do {                                                                         \
    bool inner = false;                                                        \
    bool* saved = flag;                                                        \
    flag = &inner;                                                             \
    body flag = saved;                                                         \
  } while (false)

void macro_in_own_argument_ok() { SAVED_FLAG(SAVED_FLAG(*flag = true;);); }
