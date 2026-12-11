/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <pthread.h>
#include <stdlib.h>
#include <time.h>

/* A struct and its first member have the same address, so an unknown callee
   given the address of the first member may initialize the whole struct, as C
   APIs with a "header" first member do. Nothing says that it did write it, so
   the values and the memory held by the other members stay as they were. */

typedef struct {
  int Type;
} Hdr;

typedef struct {
  Hdr Header;
  int Buttons;
} State;

typedef struct {
  int Buttons;
  Hdr Header;
} HeaderLast;

typedef struct {
  Hdr Header;
  int* p;
} Holder;

typedef struct {
  State Inner;
  int Extra;
} Outer;

typedef struct {
  int : 8;
  Hdr Header;
  int Buttons;
} Padded;

struct Locked {
  pthread_mutex_t mutex;
  int* value;
};

struct ClockRead {
  struct timespec stamp;
  int* value;
};

int get_hdr(Hdr* h);
int get_state(State* s);
int get_hdr_const(const Hdr* h);
int get_int(int* i);

int first_member_uninit_ok(void) {
  State s;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int whole_object_uninit_ok(void) {
  State s;
  if (get_state(&s) < 0) {
    return 0;
  }
  return s.Buttons;
}

int nested_first_member_uninit_ok(void) {
  State s;
  if (get_int(&s.Header.Type) < 0) {
    return 0;
  }
  return s.Buttons;
}

int outer_first_member_uninit_ok(void) {
  Outer o;
  if (get_hdr(&o.Inner.Header) < 0) {
    return 0;
  }
  return o.Extra;
}

int first_member_indirect_call_ok(int (*fill)(Hdr*)) {
  State s;
  if (fill(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int whole_object_null_ok(void) {
  Holder h;
  h.p = NULL;
  get_hdr((Hdr*)&h);
  return *h.p;
}

/* the header is not the first member: its address is not the struct's */
int non_first_member_uninit_bad(void) {
  HeaderLast s;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

/* a pointer to const cannot be written through */
int const_first_member_uninit_bad(void) {
  State s;
  if (get_hdr_const(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int sibling_object_uninit_bad(void) {
  State s, t;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return t.Buttons;
}

/* the unnamed bit-field comes first, so the header is not at the start */
int unnamed_bitfield_first_uninit_bad(void) {
  Padded s;
  if (get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

/* the callee is not handed the struct */
int heap_object_first_member_leak_bad(void) {
  State* s = (State*)malloc(sizeof(State));
  if (s == NULL) {
    return 0;
  }
  get_hdr(&s->Header);
  return 0;
}

int lock_preserves_null_bad(void) {
  struct Locked s;
  if (pthread_mutex_init(&s.mutex, NULL) != 0) {
    return 0;
  }
  s.value = NULL;
  if (pthread_mutex_lock(&s.mutex) != 0) {
    return 0;
  }
  int value = *s.value;
  pthread_mutex_unlock(&s.mutex);
  pthread_mutex_destroy(&s.mutex);
  return value;
}

void mutex_destroy_preserves_owned_pointer_bad(void) {
  struct Locked s;
  if (pthread_mutex_init(&s.mutex, NULL) != 0) {
    return;
  }
  s.value = malloc(sizeof *s.value);
  pthread_mutex_destroy(&s.mutex);
}

static void mutex_destroy_wrapper(struct Locked* s) {
  pthread_mutex_destroy(&s->mutex);
}

void mutex_destroy_summary_preserves_owned_pointer_bad(void) {
  struct Locked s;
  if (pthread_mutex_init(&s.mutex, NULL) != 0) {
    return;
  }
  s.value = malloc(sizeof *s.value);
  mutex_destroy_wrapper(&s);
}

int clock_read_preserves_null_bad(void) {
  struct ClockRead s;
  s.value = NULL;
  if (clock_gettime(CLOCK_MONOTONIC, &s.stamp) != 0) {
    return 0;
  }
  return *s.value;
}

/* the address reaches the call through a variable, which is not followed */
int FP_first_member_through_variable_ok(void) {
  State s;
  Hdr* hp = &s.Header;
  if (get_hdr(hp) < 0) {
    return 0;
  }
  return s.Buttons;
}

static void fill_through_header(State* ps) { get_hdr(&ps->Header); }

/* the callee's unknown call does not reach the members of [s] it never saw */
int FP_first_member_in_callee_ok(void) {
  State s;
  fill_through_header(&s);
  return s.Buttons;
}
