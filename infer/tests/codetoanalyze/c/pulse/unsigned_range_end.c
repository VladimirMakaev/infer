/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <limits.h>
#include <stddef.h>

// An unsigned value at most 0 is 0, and an unsigned char at least 255 is 255,
// so a later n != 0 cannot hold. The range of the type only decides this for a
// value that is the value of an object of that type: read from memory (through
// the type it was written as, from storage no other object shares), returned
// by an unknown function, or written by a model, and since then neither
// converted nor used in arithmetic (which do not wrap in the analysis). Only
// comparisons of that value itself with a constant or with another such value
// count, not facts about values that may wrap.

unsigned get_unsigned(void);
unsigned get_other_unsigned(void);
size_t get_size(void);
unsigned char get_byte(void);
int get_int(void);
void use_unsigned(unsigned);
void use_unsigned_char(unsigned char);
void use_signed_char(signed char);

void unsigned_at_most_zero_then_nonzero_ok(void) {
  unsigned n = get_unsigned();
  if (n <= 0) {
    if (n != 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void size_not_positive_then_nonzero_ok(void) {
  size_t n = get_size();
  if (!(0 < n)) {
    if (n != 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void byte_at_least_max_then_other_ok(void) {
  unsigned char b = get_byte();
  if (b >= 255) {
    if (b != 255) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// both facts in one condition, in the other order
void unsigned_nonzero_and_at_most_zero_ok(void) {
  unsigned n = get_unsigned();
  if (n != 0 && n <= 0) {
    int* p = NULL;
    *p = 42;
  }
}

// a parameter, and the object a parameter points to
void parameter_at_most_zero_then_nonzero_ok(unsigned n) {
  if (n <= 0 && n != 0) {
    int* p = NULL;
    *p = 42;
  }
}

void pointee_at_most_zero_then_nonzero_ok(unsigned* n) {
  if (*n <= 0 && *n != 0) {
    int* p = NULL;
    *p = 42;
  }
}

// a conversion to a type holding every unsigned char keeps the value
void widened_byte_at_least_max_then_other_ok(void) {
  unsigned char b = get_byte();
  unsigned w = b;
  if (w >= 255 && w != 255) {
    int* p = NULL;
    *p = 42;
  }
}

// so does one to a signed type holding every unsigned char
void byte_stored_as_int_at_least_max_then_other_ok(void) {
  unsigned char b = get_byte();
  int i = b;
  if (i >= 255 && i != 255) {
    int* p = NULL;
    *p = 42;
  }
}

// an object written by an unknown function
void get_count(unsigned* n);

void out_parameter_at_most_zero_then_nonzero_ok(void) {
  unsigned n;
  get_count(&n);
  if (n <= 0 && n != 0) {
    int* p = NULL;
    *p = 42;
  }
}

void consume_count(unsigned n, int* p) {
  if (n != 0) {
    *p = 42;
  }
}

// the callee's condition is on the caller's value
void zero_count_to_callee_ok(void) {
  unsigned n = get_unsigned();
  int* p = NULL;
  if (n <= 0) {
    consume_count(n, p);
  }
}

// controls: 0 itself is reachable, and a signed value can be negative
void unsigned_zero_bad(void) {
  unsigned n = get_unsigned();
  if (n <= 0) {
    int* p = NULL;
    *p = 42;
  }
}

// a bound above the lower end leaves a nonzero value: n == 1
void unsigned_at_most_one_then_nonzero_bad(void) {
  unsigned n = get_unsigned();
  if (n <= 1) {
    if (n != 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void signed_at_most_zero_then_nonzero_bad(void) {
  int n = get_int();
  if (n <= 0) {
    if (n != 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void byte_below_max_bad(void) {
  unsigned char b = get_byte();
  if (b >= 254) {
    if (b != 255) {
      int* p = NULL;
      *p = 42;
    }
  }
}

void nonzero_count_to_callee_bad(void) {
  unsigned n = get_unsigned();
  int* p = NULL;
  if (n <= 1) {
    consume_count(n, p);
  }
}

// a value stored into an unsigned object is not the object's value: x - 1 is
// -1 for x == 0, while y is UINT_MAX
void narrowing_store_then_lower_end_bad(void) {
  int x = get_int();
  unsigned y = x - 1;
  use_unsigned(y);
  if (x - 1 <= 0 && x - 1 != 0) {
    int* p = NULL;
    *p = 42;
  }
}

void narrowing_store_then_lower_end_reversed_bad(void) {
  int x = get_int();
  unsigned y = x - 1;
  use_unsigned(y);
  if (x - 1 != 0 && x - 1 <= 0) {
    int* p = NULL;
    *p = 42;
  }
}

// x + 1 is 256 for x == 255
void narrowing_byte_store_then_upper_end_bad(void) {
  int x = get_int();
  unsigned char y = x + 1;
  use_unsigned_char(y);
  if (x + 1 >= UCHAR_MAX && x + 1 != UCHAR_MAX) {
    int* p = NULL;
    *p = 42;
  }
}

void narrowing_signed_byte_store_then_upper_end_bad(void) {
  int x = get_int();
  signed char y = x + 1;
  use_signed_char(y);
  if (x + 1 >= SCHAR_MAX && x + 1 != SCHAR_MAX) {
    int* p = NULL;
    *p = 42;
  }
}

void upper_end_then_narrowing_byte_store_bad(void) {
  int x = get_int();
  if (x + 1 >= UCHAR_MAX && x + 1 != UCHAR_MAX) {
    unsigned char y = x + 1;
    use_unsigned_char(y);
    int* p = NULL;
    *p = 42;
  }
}

// (int)x is -1 for x == UINT_MAX
void signed_conversion_then_lower_end_bad(void) {
  unsigned x = get_unsigned();
  if ((int)x <= 0 && (int)x != 0) {
    int* p = NULL;
    *p = 42;
  }
}

// so is a read of x as an int
void signed_read_then_lower_end_bad(void) {
  unsigned x = get_unsigned();
  int i = *(int*)&x;
  if (i <= 0 && i != 0) {
    int* p = NULL;
    *p = 42;
  }
}

// n + 1 is 0 for n == UINT_MAX
void wrapping_sum_then_nonzero_bad(void) {
  unsigned n = get_unsigned();
  if (n + 1 <= 1) {
    if (n != 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

int wraps_to_at_most_one(unsigned n) { return n + 1 <= 1; }

void wrapping_sum_in_callee_then_nonzero_bad(void) {
  unsigned n = get_unsigned();
  if (wraps_to_at_most_one(n)) {
    if (n != 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

int signed_at_most_zero(unsigned n) { return (int)n <= 0; }

void signed_conversion_in_callee_then_nonzero_bad(void) {
  unsigned n = get_unsigned();
  if (signed_at_most_zero(n)) {
    if (n != 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// m is UINT_MAX, then so is n
void equal_to_converted_value_bad(void) {
  unsigned m = get_unsigned();
  int x = (int)m;
  if (x <= 0 && x != 0) {
    unsigned n = get_other_unsigned();
    if (n == m) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// m is UINT_MAX, and the second call returns the same value
void same_call_after_conversion_bad(void) {
  unsigned m = get_unsigned();
  int x = (int)m;
  if (x <= 0 && x != 0) {
    unsigned n = get_unsigned();
    if (n != 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

struct bits {
  unsigned f : 3;
};

// a bit-field read in a comparison is promoted to int
void bit_field_compared_then_nonzero_bad(struct bits* s) {
  unsigned n = get_unsigned();
  s->f = n;
  if (s->f <= 0) {
    if (n != 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// the field holds n modulo 8: n == 8 stores 0
void bit_field_read_back_then_nonzero_bad(struct bits* s) {
  unsigned n = get_unsigned();
  s->f = n;
  unsigned m = s->f;
  if (m <= 0) {
    if (n != 0) {
      int* p = NULL;
      *p = 42;
    }
  }
}

// m - 1 is UINT_MAX for m == 0, so n <= m - 1 holds for n == 1
void wrapped_peer_underflow_bad(unsigned n, unsigned m) {
  if (m <= 1 && n <= m - 1 && n != 0) {
    int* p = NULL;
    *p = 42;
  }
}

void wrapped_peer_underflow_reversed_bad(unsigned n, unsigned m) {
  if (n != 0 && m <= 1 && n <= m - 1) {
    int* p = NULL;
    *p = 42;
  }
}

// n <= w is a fact about n, w <= m - 1 is not: n == 1, w == 1, m == 0
void bound_by_value_bound_by_wrapped_bad(unsigned n, unsigned w, unsigned m) {
  if (n <= w && w <= m - 1 && m <= 1 && n != 0) {
    int* p = NULL;
    *p = 42;
  }
}

// an exact value bounded by another one that is at its end
void bound_by_value_at_lower_end_ok(unsigned n, unsigned w) {
  if (n <= w && w <= 0 && n != 0) {
    int* p = NULL;
    *p = 42;
  }
}

// a variable holding a literal
void bound_by_zero_variable_ok(unsigned n) {
  unsigned zero = 0;
  if (n <= zero && n != 0) {
    int* p = NULL;
    *p = 42;
  }
}

// the first test of a loop that starts at 0
void loop_entry_ok(size_t n) {
  if (n == 0) {
    return;
  }
  size_t i = 0;
  if (!(i < n)) {
    int* p = NULL;
    *p = 42;
  }
}

// the whole of n is not the byte written into it: n == 0x01010100 with a zero
// byte
unsigned char opaque_byte(void);

void partial_store_then_full_load_bad(void) {
  unsigned n = 0x01010100u;
  *(unsigned char*)&n = opaque_byte();
  if (n >= UCHAR_MAX && n != UCHAR_MAX) {
    int* p = NULL;
    *p = 42;
  }
}

void read_full(unsigned* n, int* p) {
  if (*n >= UCHAR_MAX && *n != UCHAR_MAX) {
    *p = 42;
  }
}

void partial_store_then_full_load_in_callee_bad(void) {
  unsigned n = 0x01010100u;
  *(unsigned char*)&n = opaque_byte();
  read_full(&n, NULL);
}

// the callee reads the whole of an unsigned that holds a byte
void widened_byte_to_callee_ok(void) {
  unsigned n = opaque_byte();
  read_full(&n, NULL);
}

// a byte converted to unsigned and stored as one is still at most UCHAR_MAX
void widened_byte_through_pointer_ok(unsigned* n) {
  unsigned char b = opaque_byte();
  *n = b;
  if (*n >= UCHAR_MAX && *n != UCHAR_MAX) {
    int* p = NULL;
    *p = 42;
  }
}

// the same wraparound split between a caller and a callee
void consume_with_wrapped_bound(unsigned n, unsigned m, int* p) {
  if (m <= 1 && n <= m - 1) {
    *p = 42;
  }
}

void wrapped_opaque_to_callee_bad(void) {
  unsigned n = get_unsigned(), m = get_other_unsigned();
  if (n != 0) {
    consume_with_wrapped_bound(n, m, NULL);
  }
}

void wrapped_opaque_from_caller_bad(void) {
  unsigned n = get_unsigned(), m = get_other_unsigned();
  if (m <= 1 && n <= m - 1) {
    consume_count(n, NULL);
  }
}

void consume_with_simple_wrapped_bound(unsigned n, unsigned m, int* p) {
  if (n <= m - 1) {
    *p = 42;
  }
}

void wrapped_opaque_split_bad(void) {
  unsigned n = get_unsigned(), m = get_other_unsigned();
  if (m <= 1 && n != 0) {
    consume_with_simple_wrapped_bound(n, m, NULL);
  }
}

// a literal written into one byte of k is not the value of k: k == 0x100, so
// n == 1 passes n <= k
void partial_literal_store_bound_bad(unsigned n) {
  unsigned k = 0x100u;
  *(unsigned char*)&k = 0;
  if (n <= k && n != 0) {
    int* p = NULL;
    *p = 42;
  }
}

void partial_literal_store_bound_reversed_bad(unsigned n) {
  unsigned k = 0x100u;
  *(unsigned char*)&k = 0;
  if (k >= n && n != 0) {
    int* p = NULL;
    *p = 42;
  }
}

void full_literal_store_bound_ok(unsigned n) {
  unsigned k = 0x100u;
  k = 0;
  if (n <= k && n != 0) {
    int* p = NULL;
    *p = 42;
  }
}

// a callee that reads *q leaves what the caller knows of *q as it was
unsigned read_unsigned(unsigned* q) { return *q; }

void reread_after_callee_read_ok(unsigned* q) {
  use_unsigned(*q);
  read_unsigned(q);
  if (*q <= 0 && *q != 0) {
    int* p = NULL;
    *p = 42;
  }
}

// the members of a union share their storage, which Pulse keeps in separate
// cells: x->low = 0 clears the low byte of x->u, so n == 1 leaves x->u == 0
union word {
  unsigned u;
  unsigned char low;
};

void union_member_overwrite_bad(union word* x) {
  unsigned n = get_unsigned();
  x->u = n;
  x->low = 0;
  if (x->u <= 0 && n != 0) {
    int* p = NULL;
    *p = 42;
  }
}

void union_local_overwrite_bad(void) {
  union word x;
  unsigned n = get_unsigned();
  x.u = n;
  x.low = 0;
  unsigned m = x.u;
  if (m <= 0 && n != 0) {
    int* p = NULL;
    *p = 42;
  }
}

unsigned read_word(union word* x) { return x->u; }

void union_member_in_callee_bad(union word* x) {
  unsigned n = get_unsigned();
  x->u = n;
  x->low = 0;
  if (read_word(x) <= 0 && n != 0) {
    int* p = NULL;
    *p = 42;
  }
}

void union_member_through_pointer_bad(void) {
  union word x;
  unsigned* u = &x.u;
  unsigned n = get_unsigned();
  *u = n;
  x.low = 0;
  if (*u <= 0 && n != 0) {
    int* p = NULL;
    *p = 42;
  }
}

// x.low = 1 makes x.u 1
void union_literal_bound_bad(unsigned n) {
  union word x;
  x.u = 0;
  x.low = 1;
  if (n <= x.u && n != 0) {
    int* p = NULL;
    *p = 42;
  }
}

// so do a struct or a byte array laid over an unsigned, and an unsigned laid
// over a struct: m == 1 (m == 256 for the second byte) leaves n == 0
struct low_byte {
  unsigned char b;
};

void struct_pun_partial_bad(void) {
  unsigned n = get_unsigned();
  unsigned m = n;
  ((struct low_byte*)&n)->b = 0;
  if (n <= 0 && m != 0) {
    int* p = NULL;
    *p = 42;
  }
}

void byte_array_pun_bad(void) {
  unsigned n = get_unsigned();
  unsigned m = n;
  unsigned char* q = (unsigned char*)&n;
  q[1] = 0;
  if (n <= 0 && m != 0) {
    int* p = NULL;
    *p = 42;
  }
}

struct word_field {
  unsigned a;
};

void scalar_over_struct_bad(void) {
  struct word_field s;
  unsigned n = get_unsigned();
  s.a = n;
  *(unsigned char*)&s = 0;
  if (s.a <= 0 && n != 0) {
    int* p = NULL;
    *p = 42;
  }
}

// Pulse takes distinct pointers, and a pointer and a global, to reach distinct
// objects: for p == q (p == &global_count) the write makes the second read 0
// while n == 1
struct holder {
  unsigned x;
};

void FN_alias_formals_bad(struct holder* p, struct holder* q) {
  unsigned n = p->x;
  q->x = 0;
  if (p->x <= 0 && n != 0) {
    int* r = NULL;
    *r = 42;
  }
}

unsigned global_count;

void FN_alias_global_bad(unsigned* p) {
  unsigned n = global_count;
  *p = 0;
  if (global_count <= 0 && n != 0) {
    int* r = NULL;
    *r = 42;
  }
}
