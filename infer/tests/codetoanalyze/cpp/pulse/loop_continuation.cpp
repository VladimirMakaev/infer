/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

extern "C" int open(const char*, int, ...);
extern "C" int close(int);
extern "C" int strcmp(const char*, const char*);
extern "C" void* malloc(unsigned long);
extern "C" void free(void*);
extern "C" long probe_path(const char*, unsigned);

// Each loop below runs more times than the ordinary analysis unrolls a loop
// (widening) or has disjuncts for, so without continuing past that cut-off
// nothing after the loop is ever analyzed. Tables of string literals differ: a
// string literal is not known to be non-null, so the ordinary analysis may
// leave such a loop at each iteration it unrolls, and it reports what follows
// the loop unless that depends on the rank at the sentinel. For the same
// reason a guard over a string literal is not decided exactly, so such a loop
// is never continued: the string-table fixtures below are reported without the
// continuation.

namespace loop_continuation {

void observe(const char*);
void observe_table(const char**);

// a captured, loop-free wrapper of a declared-only primitive call
static long probe_wrapper(const char* path, unsigned flags) {
  return probe_path(path, flags);
}

// a captured callee with a loop of its own
static int count_down(int n) {
  int steps = 0;
  while (n > 0) {
    n--;
    steps++;
  }
  return steps;
}

struct Base {
  virtual void visit(const char*);
};

struct MountRow {
  const char* path;
  int is_dir;
  int handle;
};

// A local record table ended by a null discriminator; the body writes another
// field of the record and calls a wrapper with the loaded values.
void record_table_resource_bad() {
  int fd = open("input", 0);
  if (fd < 0)
    return;
  MountRow rows[] = {{"a", 1, -1},
                     {"b", 0, -1},
                     {"c", 1, -1},
                     {"d", 0, -1},
                     {"e", 0, -1},
                     {"f", 0, -1},
                     {nullptr, 0, -1}};
  for (int i = 0; rows[i].path; i++) {
    unsigned flags = 1;
    if (rows[i].is_dir)
      flags |= 2;
    rows[i].handle = (int)probe_wrapper(rows[i].path, flags);
    if (rows[i].handle >= 0)
      observe(rows[i].path);
  }
  if (probe_path("enter", 0) < 0)
    return; // fd leaks here
  close(fd);
}

void record_table_close_ok() {
  int fd = open("input", 0);
  if (fd < 0)
    return;
  MountRow rows[] = {{"a", 1, -1},
                     {"b", 0, -1},
                     {"c", 1, -1},
                     {"d", 0, -1},
                     {"e", 0, -1},
                     {"f", 0, -1},
                     {nullptr, 0, -1}};
  for (int i = 0; rows[i].path; i++) {
    rows[i].handle = (int)probe_wrapper(rows[i].path, 0);
  }
  if (probe_path("enter", 0) < 0) {
    close(fd);
    return;
  }
  close(fd);
}

int local_four_bad() {
  const char* rows[] = {"a", "b", "c", "d", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    observe(rows[i]);
  int* missing = nullptr;
  return *missing;
}

int local_six_bad() {
  const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    observe(rows[i]);
  int* missing = nullptr;
  return *missing;
}

int local_thirteen_bad() {
  const char* rows[] = {"a", "b", "c", "d", "e", "f", "g",
                        "h", "i", "j", "k", "l", "m", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    observe(rows[i]);
  int* missing = nullptr;
  return *missing;
}

void local_six_resource_bad() {
  int fd = open("input", 0);
  if (fd < 0)
    return;
  const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    observe(rows[i]);
}

// Leaving the loop early gives ranks below 6 only, and the continuation does
// not cover string tables (see the top of the file).
int FN_string_table_exit_rank_bad() {
  const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  unsigned i;
  for (i = 0; rows[i]; ++i)
    observe(rows[i]);
  if (i == 6) {
    int* missing = nullptr;
    return *missing;
  }
  return 0;
}

void local_six_close_ok() {
  int fd = open("input", 0);
  if (fd < 0)
    return;
  const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    observe(rows[i]);
  close(fd);
}

void local_thirteen_close_ok() {
  int fd = open("input", 0);
  if (fd < 0)
    return;
  const char* rows[] = {"a", "b", "c", "d", "e", "f", "g",
                        "h", "i", "j", "k", "l", "m", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    observe(rows[i]);
  close(fd);
}

int counted_four_bad() {
  for (unsigned i = 0; i < 4; ++i)
    observe("entry");
  int* missing = nullptr;
  return *missing;
}

int counted_thirteen_bad() {
  for (unsigned i = 0; i < 13; ++i)
    observe("entry");
  int* missing = nullptr;
  return *missing;
}

// 32 traversals is the ceiling, and is reached
int counted_thirty_two_bad() {
  for (unsigned i = 0; i < 32; ++i)
    observe("entry");
  int* missing = nullptr;
  return *missing;
}

// 4 x 6 inner traversals and 4 outer ones: 28
int counted_nested_bad() {
  for (unsigned outer = 0; outer < 4; ++outer)
    for (unsigned inner = 0; inner < 6; ++inner)
      observe("entry");
  int* missing = nullptr;
  return *missing;
}

void counted_close_ok() {
  int fd = open("input", 0);
  if (fd < 0)
    return;
  for (unsigned i = 0; i < 6; ++i)
    observe("entry");
  close(fd);
}

void cleanup_after_six_iterations_ok() {
  void* owned = malloc(16);
  if (!owned)
    return;
  for (int i = 0; i < 6; ++i)
    observe("entry");
  free(owned);
}

// The writes of a fill loop happen before the real loop exit is taken.
int initialized_prefix_four_ok() {
  int values[4];
  for (int i = 0; i < 4; ++i)
    values[i] = i;
  return values[3];
}

int initialized_prefix_thirteen_ok() {
  int values[13];
  for (int i = 0; i < 13; ++i)
    values[i] = i;
  return values[12];
}

int null_cell_after_fill_bad() {
  int value = 1;
  int* rows[6];
  for (int i = 0; i < 6; ++i)
    rows[i] = i == 5 ? nullptr : &value;
  return *rows[5];
}

int store_then_reread_bad() {
  int value = 1;
  int* rows[6];
  for (int i = 0; i < 6; ++i)
    rows[i] = &value;
  int first = *rows[5];
  rows[5] = nullptr;
  return first + *rows[5];
}

int alias_store_then_reread_bad() {
  int value = 1;
  int* rows[6];
  for (int i = 0; i < 6; ++i)
    rows[i] = &value;
  int** alias = &rows[5];
  *alias = nullptr;
  return *rows[5];
}

// a guard over a bit operation is not decided exactly: no continuation
int FN_derived_overwritten_each_iteration_bad() {
  int derived = 0;
  for (unsigned i = 0; i < 6; ++i) {
    derived = static_cast<int>(i & 1);
    if (derived)
      observe("odd");
  }
  int* missing = nullptr;
  return *missing + derived;
}

// The disjunct cap, not the widening bound, cuts this two-step loop off: the
// head is full of first-iteration states when the second iteration returns.
bool choose(unsigned);

int cap_only_bad() {
  unsigned count = 0;
  for (unsigned i = 0; i < 2; ++i) {
    if (choose(0))
      count += 1;
    if (choose(1))
      count += 2;
    if (choose(2))
      count += 4;
    if (choose(3))
      count += 8;
    if (choose(4))
      count += 16;
    if (choose(5))
      count += 32;
  }
  int* missing = nullptr;
  return *missing + static_cast<int>(count);
}

// 4 x 7 inner traversals and 4 outer ones: 32, the ceiling
int counted_nested_thirty_two_bad() {
  for (unsigned outer = 0; outer < 4; ++outer)
    for (unsigned inner = 0; inner < 7; ++inner)
      observe("entry");
  int* missing = nullptr;
  return *missing;
}

// Loops that cannot be shown to finish keep the ordinary cut-off.

// A conversion to bool collapses the rank to 0 or 1: only the first two cells
// are read, and neither loop ever exits. The FP rows below come from the string
// literals (see the top of the file), not from a continuation.
int FP_bool_rank_sentinel_ok() {
  const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  for (unsigned i = 0; rows[static_cast<bool>(i)]; ++i)
    observe(rows[0]);
  int* missing = nullptr;
  return *missing;
}

int bool_rank_counted_ok() {
  for (unsigned i = 0; (bool)i != 6; ++i)
    observe("entry");
  int* missing = nullptr;
  return *missing;
}

int FP_cyclic_mask_never_exits_ok() {
  const char* rows[] = {"a", "b"};
  for (unsigned i = 0; rows[i & 1]; ++i)
    observe(rows[i & 1]);
  int* missing = nullptr;
  return *missing;
}

int cyclic_counter_never_exits_ok() {
  for (unsigned i = 0; i < 2; i = (i + 1) & 1)
    observe("entry");
  int* missing = nullptr;
  return *missing;
}

int constant_reset_never_exits_ok() {
  unsigned i = 0;
  while (i < 1) {
    observe("entry");
    i = 0;
  }
  int* missing = nullptr;
  return *missing;
}

// Limitations: each loop below finishes, but what bounds it is not proved, so
// the ordinary cut-off is kept and nothing after the loop is analyzed.

// more traversals than the ceiling
int FN_counted_thirty_three_bad() {
  for (unsigned i = 0; i < 33; ++i)
    observe("entry");
  int* missing = nullptr;
  return *missing;
}

// the start of the rank is not known
int FN_rank_from_parameter_bad(unsigned start) {
  if (start > 2)
    return 0;
  for (unsigned i = start; i < 8; ++i)
    observe("entry");
  int* missing = nullptr;
  return *missing;
}

// the body changes the rank
int FN_rank_written_in_body_bad() {
  for (unsigned i = 0; i < 8; ++i) {
    observe("entry");
    if (i == 3)
      i = 4;
  }
  int* missing = nullptr;
  return *missing;
}

// not a unit stride
int FN_stride_two_bad() {
  for (unsigned i = 0; i < 16; i += 2)
    observe("entry");
  int* missing = nullptr;
  return *missing;
}

// the body writes a discriminator of the table (reported through the string
// literals, see the top of the file)
int discriminator_written_bad() {
  const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  for (unsigned i = 0; rows[i]; ++i) {
    observe(rows[i]);
    rows[6] = nullptr;
  }
  int* missing = nullptr;
  return *missing;
}

// The table's address is passed to a callee: no certificate, and the
// ordinary analysis, which no longer knows the cells, reports past the loop.
int escaped_table_bad() {
  const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  observe_table(rows);
  for (unsigned i = 0; rows[i]; ++i)
    observe(rows[i]);
  int* missing = nullptr;
  return *missing;
}

// A mutable global table can be changed by any call: no certificate, and the
// ordinary analysis, which does not know its cells, reports past the loop.
const char* global_rows[] = {"a", "b", "c", "d", "e", "f", nullptr};

int global_storage_bad() {
  for (unsigned i = 0; global_rows[i]; ++i)
    observe(global_rows[i]);
  int* missing = nullptr;
  return *missing;
}

// dynamic dispatch in the body
int FN_virtual_call_in_body_bad(Base* base) {
  for (unsigned i = 0; i < 6; ++i)
    base->visit("entry");
  int* missing = nullptr;
  return *missing;
}

// a call through a function pointer in the body
int FN_function_pointer_in_body_bad(void (*visit)(const char*)) {
  for (unsigned i = 0; i < 6; ++i)
    visit("entry");
  int* missing = nullptr;
  return *missing;
}

// a captured callee with a loop in the body
int FN_cyclic_callee_in_body_bad() {
  for (unsigned i = 0; i < 6; ++i)
    count_down(3);
  int* missing = nullptr;
  return *missing;
}

// a store through a pointer in the body
int FN_store_through_pointer_bad(int* out) {
  for (unsigned i = 0; i < 6; ++i)
    *out = static_cast<int>(i);
  int* missing = nullptr;
  return *missing;
}

// The continuation covers the certified loop and the code after it up to the
// next loop: a later loop of unknown length is not entered. Reported through
// the string literals (see the top of the file).
int after_later_loop_bad(int n) {
  const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    observe(rows[i]);
  for (int j = 0; j < n; ++j)
    observe("later");
  int* missing = nullptr;
  return *missing;
}

// The fields of a union overlap: writing [alias] changes [tag], so the
// sentinel is not protected. The loop really exits at 7, never at 6.
union Slot {
  const char* tag;
  const char* alias;
};

int union_overlap_ok() {
  Slot table[8] = {};
  table[0].tag = "a";
  table[1].tag = "b";
  table[2].tag = "c";
  table[3].tag = "d";
  table[4].tag = "e";
  table[5].tag = "f";
  table[6].tag = nullptr;
  table[7].tag = nullptr;
  int i = 0;
  for (; table[i].tag; ++i)
    if (i == 5)
      table[6].alias = "g";
  if (i == 6) {
    int* p = nullptr;
    return *p;
  }
  return i;
}

// A store through a pointer to a cell cast to another record type is a store
// to a field the table's record does not have; natively it overwrites [tag].
struct TagRow {
  const char* tag;
  int x;
};

struct NameRow {
  const char* name;
  int y;
};

// The loop really exits at 7, never at 6.
int punned_store_in_body_ok() {
  TagRow table[8] = {{"a", 0},
                     {"b", 0},
                     {"c", 0},
                     {"d", 0},
                     {"e", 0},
                     {"f", 0},
                     {nullptr, 0},
                     {nullptr, 0}};
  int i = 0;
  for (; table[i].tag; ++i)
    if (i == 5)
      ((NameRow*)&table[6])->name = "g";
  if (i == 6) {
    int* p = nullptr;
    return *p;
  }
  return i;
}

// The store before the loop already overwrites the sentinel: the loop exits at 7.
int punned_store_in_initializer_ok() {
  TagRow table[8] = {{"a", 0},
                     {"b", 0},
                     {"c", 0},
                     {"d", 0},
                     {"e", 0},
                     {"f", 0},
                     {nullptr, 0},
                     {nullptr, 0}};
  ((NameRow*)&table[6])->name = "g";
  int i = 0;
  for (; table[i].tag; ++i)
    observe(table[i].tag);
  if (i == 6) {
    int* p = nullptr;
    return *p;
  }
  return i;
}

struct FirstCell {
  const char* first;
};

// The same through a table of pointers: the loop exits at 7.
int punned_store_scalar_table_ok() {
  const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr, nullptr};
  ((FirstCell*)&rows[6])->first = "g";
  int i = 0;
  for (; rows[i]; ++i)
    observe(rows[i]);
  if (i == 6) {
    int* p = nullptr;
    return *p;
  }
  return i;
}

struct WideRank {
  int value;
};

// The rank starts at 7, not 0: the loop body never runs.
int punned_store_to_rank_ok() {
  int i = 0;
  ((WideRank*)&i)->value = 7;
  for (; i < 6; ++i)
    observe("entry");
  if (i == 6) {
    int* p = nullptr;
    return *p;
  }
  return i;
}

// A store or load at a type wider than the declared one covers more than the
// declared location: 8 bytes at [&table[6].x] also overwrite [table[6].tag].
struct IntTagRow {
  int x;
  int tag;
};

// The loop really exits at 6, never at 7.
int wide_store_in_body_ok() {
  IntTagRow table[9] = {
      {0, 1}, {0, 1}, {0, 1}, {0, 1}, {0, 1}, {0, 1}, {0, 1}, {0, 0}, {0, 0}};
  int i = 0;
  for (; table[i].tag; ++i)
    if (i == 5)
      *(double*)&table[6].x = 0.0;
  if (i == 7) {
    int* p = nullptr;
    return *p;
  }
  return i;
}

int wide_store_in_initializer_ok() {
  IntTagRow table[9] = {
      {0, 1}, {0, 1}, {0, 1}, {0, 1}, {0, 1}, {0, 1}, {0, 1}, {0, 0}, {0, 0}};
  *(double*)&table[6].x = 0.0;
  int i = 0;
  for (; table[i].tag; ++i)
    observe("entry");
  if (i == 7) {
    int* p = nullptr;
    return *p;
  }
  return i;
}

int pointer_store_to_int_field_ok() {
  IntTagRow table[9] = {
      {0, 1}, {0, 1}, {0, 1}, {0, 1}, {0, 1}, {0, 1}, {0, 1}, {0, 0}, {0, 0}};
  int i = 0;
  for (; table[i].tag; ++i)
    if (i == 5)
      *reinterpret_cast<void**>(&table[6].x) = nullptr;
  if (i == 7) {
    int* p = nullptr;
    return *p;
  }
  return i;
}

// The loop starts at 6 and stops there: the store zeroes rows[6] too.
int wide_store_to_scalar_cell_ok() {
  int rows[16] = {1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0};
  *(double*)&rows[5] = 0.0;
  int i = 6;
  for (; rows[i]; ++i)
    observe("entry");
  if (i == 15) {
    int* p = nullptr;
    return *p;
  }
  return i;
}

// The guard reads [x] and [tag] as one double: it is non-zero up to row 6.
int wide_guard_load_ok() {
  IntTagRow table[9] = {
      {1, 1}, {1, 1}, {1, 1}, {1, 1}, {1, 1}, {1, 1}, {0, 1}, {0, 0}, {0, 0}};
  int i = 0;
  for (; *(double*)&table[i].x; ++i)
    observe("entry");
  if (i == 6) {
    int* p = nullptr;
    return *p;
  }
  return i;
}

// The frontend drops the width of a bit-field: 2 stored into one bit is 0,
// so the loop exits at 6, never at 8.
struct BitTagRow {
  unsigned tag : 1;
  int x;
};

int bitfield_discriminator_ok() {
  BitTagRow table[9] = {
      {1, 0}, {1, 0}, {1, 0}, {1, 0}, {1, 0}, {1, 0}, {2, 0}, {1, 0}, {0, 0}};
  int i = 0;
  for (; table[i].tag; ++i)
    observe("entry");
  if (i == 8) {
    int* p = nullptr;
    return *p;
  }
  return i;
}

// A store to the rank or to another local of the loop at a type other than its
// declared one, and an even integer tag, are not certified: each loop below
// finishes and the dereference after it is reachable.
int FN_pointer_store_to_rank_bad() {
  long long i = 1;
  *(void**)&i = nullptr;
  for (; i < 6; ++i)
    observe("entry");
  int* p = nullptr;
  return *p;
}

struct WideCounter {
  long long count;
  int other;
};

// reported through the string literals (see the top of the file)
int float_store_to_local_in_body_bad() {
  const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  WideCounter seen = {0, 0};
  for (unsigned i = 0; rows[i]; ++i)
    *(float*)&seen.count = 1.0f;
  int* p = nullptr;
  return *p + seen.other;
}

int FN_even_tag_table_bad() {
  IntTagRow table[] = {
      {0, 2}, {0, 2}, {0, 2}, {0, 2}, {0, 2}, {0, 2}, {0, 0}};
  int i = 0;
  for (; table[i].tag; ++i)
    observe("entry");
  int* p = nullptr;
  return *p;
}

// Each loop below really exits at 6, but the certificate alone takes it to exit
// later. Their guards test values the arithmetic does not represent exactly (a
// string literal, an address converted to an integer), so neither is continued.

// Two records declared in different blocks of one function get the same type
// name, so the inner one's [x] is taken to be the table's [x], while it sits
// where the table's [tag] is: the store zeroes [table[6].tag].
int same_named_block_records_ok() {
  int i = 0;
  {
    struct Row {
      const char* tag;
      const char* x;
    };
    Row table[8] = {{"a", nullptr},
                    {"b", nullptr},
                    {"c", nullptr},
                    {"d", nullptr},
                    {"e", nullptr},
                    {"f", nullptr},
                    {"g", nullptr},
                    {nullptr, nullptr}};
    for (; table[i].tag; ++i)
      if (i == 5) {
        struct Row {
          const char* x;
          const char* tag;
        };
        reinterpret_cast<Row*>(&table[6])->x = nullptr;
      }
  }
  if (i == 7) {
    int* p = nullptr;
    return *p;
  }
  return i;
}

// An address converted to a narrow integer is taken to be the address, which
// is non-zero, while its low byte is 0 here.
alignas(256) static char anchor;

struct ByteTagRow {
  unsigned char tag;
  int x;
};

int narrow_address_tag_ok() {
  ByteTagRow table[9] = {{1, 0},
                         {1, 0},
                         {1, 0},
                         {1, 0},
                         {1, 0},
                         {1, 0},
                         {(unsigned char)(unsigned long)&anchor, 0},
                         {1, 0},
                         {0, 0}};
  int i = 0;
  for (; table[i].tag; ++i)
    observe("entry");
  if (i == 8) {
    int* p = nullptr;
    return *p;
  }
  return i;
}

// A handler that jumps back before the loop closes a cycle through an
// exceptional edge: the loop never exits normally and is not certified.
static volatile unsigned progress;

static void gate(unsigned i) {
  progress = i;
  if (i == 4)
    throw 1;
}

int catch_and_restart_ok() {
retry:
  try {
    for (unsigned i = 0; i < 6; ++i)
      gate(i);
  } catch (int) {
    goto retry;
  }
  int* p = nullptr;
  return *p;
}

// The captured callee after the loop leads back here: it is not a leaf, so
// the loop is not certified and nothing is analyzed on its behalf.
int recursion_wrapper(int n);
int recursion_leaf(int n);

int loop_then_recursive_wrapper_ok(int n) {
  for (unsigned i = 0; i < 6; ++i)
    observe("entry");
  return recursion_wrapper(n);
}

int recursion_wrapper(int n) { return recursion_leaf(n); }

int recursion_leaf(int n) {
  if (n <= 0)
    return 0;
  return loop_then_recursive_wrapper_ok(n - 1);
}

// The continuation is local to a procedure: a caller of a function whose
// not-found outcome lies past a cut-off loop does not learn that outcome. Here
// the string literals let the ordinary analysis reach it (see the file top).
int lookup_index_six(const char* key) {
  const char* rows[] = {"a", "b", "c", "d", "e", "f", nullptr};
  for (unsigned i = 0; rows[i]; ++i)
    if (strcmp(rows[i], key) == 0)
      return static_cast<int>(i);
  return -1;
}

int caller_index_not_found_six_bad() {
  if (lookup_index_six("absent") == -1) {
    int* missing = nullptr;
    return *missing;
  }
  return 0;
}

} // namespace loop_continuation
