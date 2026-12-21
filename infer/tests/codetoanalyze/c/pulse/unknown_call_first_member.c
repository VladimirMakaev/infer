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
   given the address of the first member may initialize the whole struct. C
   APIs whose structs start with a header work so: the caller writes the header,
   a tag or a whole copy of a header, and the callee fills the rest. Most
   callees given such an address write only the member, as clock_gettime given
   a timespec or the pthread_mutex functions given a mutex, so without a write
   into the member before the call nothing changes. Nothing says that the
   callee did write the struct, so the values and the memory held by the other
   members stay as they were. */

typedef struct {
  int Type;
  double Time;
} FmHdr;

typedef struct {
  FmHdr Header;
  int Buttons;
} FmState;

typedef struct {
  int Buttons;
  FmHdr Header;
} FmHeaderLast;

typedef struct {
  FmHdr Header;
  int* p;
} FmHolder;

typedef struct {
  FmHdr Header;
  const int* p;
} FmPointing;

typedef struct {
  FmState Inner;
  int Extra;
} FmOuter;

typedef struct {
  int : 8;
  FmHdr Header;
  int Buttons;
} FmPadded;

struct FmLocked {
  pthread_mutex_t mutex;
  int* value;
};

struct FmLockedCount {
  pthread_mutex_t mutex;
  int count;
};

struct FmClock {
  struct timespec stamp;
  int sample;
};

struct FmClockHolder {
  struct timespec stamp;
  int* value;
};

struct FmClockPointing {
  struct timespec stamp;
  const int* sample;
};

int fm_get_hdr(FmHdr* h);
int fm_get_state(FmState* s);
int fm_get_hdr_const(const FmHdr* h);
int fm_get_type(int* type);

int tag_stored_header_uninit_ok(void) {
  FmState s;
  s.Header.Type = 1;
  if (fm_get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int copied_header_uninit_ok(const FmHdr* h) {
  FmState s;
  s.Header = *h;
  if (fm_get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int nested_tag_stored_header_uninit_ok(void) {
  FmOuter o;
  o.Inner.Header.Type = 1;
  if (fm_get_hdr(&o.Inner.Header) < 0) {
    return 0;
  }
  return o.Extra;
}

int heap_tag_stored_header_uninit_ok(void) {
  FmState* s = (FmState*)malloc(sizeof(FmState));
  if (s == NULL) {
    return 0;
  }
  s->Header.Type = 1;
  int buttons = 0;
  if (fm_get_hdr(&s->Header) >= 0) {
    buttons = s->Buttons;
  }
  free(s);
  return buttons;
}

int tag_stored_header_indirect_call_ok(int (*fill)(FmHdr*)) {
  FmState s;
  s.Header.Type = 1;
  if (fill(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int whole_object_uninit_ok(void) {
  FmState s;
  if (fm_get_state(&s) < 0) {
    return 0;
  }
  return s.Buttons;
}

int whole_object_null_ok(void) {
  FmHolder h;
  h.p = NULL;
  fm_get_hdr((FmHdr*)&h);
  return *h.p;
}

/* nothing was written into the header: the callee may write only the member */
int unwritten_header_uninit_bad(void) {
  FmState s;
  if (fm_get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

/* the member is a scalar, not a header */
int scalar_first_member_uninit_bad(void) {
  FmState s;
  s.Header.Type = 1;
  if (fm_get_type(&s.Header.Type) < 0) {
    return 0;
  }
  return s.Buttons;
}

/* the header is not the first member: its address is not the struct's */
int non_first_member_uninit_bad(void) {
  FmHeaderLast s;
  s.Header.Type = 1;
  if (fm_get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

/* a pointer to const cannot be written through */
int const_first_member_uninit_bad(void) {
  FmState s;
  s.Header.Type = 1;
  if (fm_get_hdr_const(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

int sibling_object_uninit_bad(void) {
  FmState s, t;
  s.Header.Type = 1;
  if (fm_get_hdr(&s.Header) < 0) {
    return 0;
  }
  return t.Buttons;
}

/* the unnamed bit-field comes first, so the header is not at the start */
int unnamed_bitfield_first_uninit_bad(void) {
  FmPadded s;
  s.Header.Type = 1;
  if (fm_get_hdr(&s.Header) < 0) {
    return 0;
  }
  return s.Buttons;
}

/* the callee may fill the struct, not what its pointers point to */
int tag_stored_header_pointed_to_uninit_bad(void) {
  const int value;
  FmPointing s;
  s.Header.Type = 1;
  s.p = &value;
  if (fm_get_hdr(&s.Header) < 0) {
    return 0;
  }
  return *s.p;
}

/* the callee is not handed the struct */
int heap_object_first_member_leak_bad(void) {
  FmState* s = (FmState*)malloc(sizeof(FmState));
  if (s == NULL) {
    return 0;
  }
  s->Header.Type = 1;
  fm_get_hdr(&s->Header);
  return 0;
}

int clock_gettime_does_not_initialize_sample_bad(void) {
  struct FmClock s;
  if (clock_gettime(CLOCK_MONOTONIC, &s.stamp) != 0) {
    return 0;
  }
  return s.sample;
}

int mutex_calls_do_not_initialize_value_bad(void) {
  struct FmLockedCount s;
  if (pthread_mutex_init(&s.mutex, NULL) != 0) {
    return 0;
  }
  if (pthread_mutex_lock(&s.mutex) != 0) {
    return 0;
  }
  int count = s.count;
  pthread_mutex_unlock(&s.mutex);
  pthread_mutex_destroy(&s.mutex);
  return count;
}

static int init_counted_mutex(struct FmLockedCount* s) {
  return pthread_mutex_init(&s->mutex, NULL);
}

int mutex_init_wrapper_then_lock_uninit_bad(void) {
  struct FmLockedCount s;
  if (init_counted_mutex(&s) != 0) {
    return 0;
  }
  if (pthread_mutex_lock(&s.mutex) != 0) {
    return 0;
  }
  int count = s.count;
  pthread_mutex_unlock(&s.mutex);
  return count;
}

int clock_gettime_does_not_initialize_pointed_to_value_bad(void) {
  const int value;
  struct FmClockPointing s;
  s.sample = &value;
  if (clock_gettime(CLOCK_MONOTONIC, &s.stamp) != 0) {
    return 0;
  }
  return value;
}

struct FmLock {
  pthread_mutex_t mutex;
  int owner;
};

struct FmGuarded {
  struct FmLock lock;
  int count;
};

int fm_lock_init(struct FmLock* l);
int fm_lock_acquire(struct FmLock* l);

/* an unknown call saw the member first, as pthread_mutex_init does before
   pthread_mutex_lock: what was written into it afterwards does not make it a
   header prepared for the later call */
int lock_initialized_then_acquired_uninit_bad(void) {
  struct FmGuarded g;
  if (fm_lock_init(&g.lock) != 0) {
    return 0;
  }
  g.lock.owner = 0;
  if (fm_lock_acquire(&g.lock) != 0) {
    return 0;
  }
  return g.count;
}

struct FmClockRef {
  struct timespec* stamp;
};

int fm_register_clock(struct FmClockRef* r);

/* what an unknown callee may have written through another argument is not a
   header the caller prepared */
int stamp_written_by_unknown_call_uninit_bad(void) {
  struct FmClock s;
  struct FmClockRef r;
  r.stamp = &s.stamp;
  fm_register_clock(&r);
  if (clock_gettime(CLOCK_MONOTONIC, &s.stamp) != 0) {
    return 0;
  }
  return s.sample;
}

int lock_preserves_null_bad(void) {
  struct FmLocked s;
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

static int lock_locked(struct FmLocked* s) { return pthread_mutex_lock(&s->mutex); }

int lock_wrapper_preserves_null_bad(void) {
  struct FmLocked s;
  if (pthread_mutex_init(&s.mutex, NULL) != 0) {
    return 0;
  }
  s.value = NULL;
  if (lock_locked(&s) != 0) {
    return 0;
  }
  int value = *s.value;
  pthread_mutex_unlock(&s.mutex);
  pthread_mutex_destroy(&s.mutex);
  return value;
}

void mutex_destroy_preserves_owned_pointer_bad(void) {
  struct FmLocked s;
  if (pthread_mutex_init(&s.mutex, NULL) != 0) {
    return;
  }
  s.value = malloc(sizeof *s.value);
  pthread_mutex_destroy(&s.mutex);
}

static void destroy_locked(struct FmLocked* s) { pthread_mutex_destroy(&s->mutex); }

void mutex_destroy_summary_preserves_owned_pointer_bad(void) {
  struct FmLocked s;
  if (pthread_mutex_init(&s.mutex, NULL) != 0) {
    return;
  }
  s.value = malloc(sizeof *s.value);
  destroy_locked(&s);
}

int clock_read_preserves_null_bad(void) {
  struct FmClockHolder s;
  s.value = NULL;
  if (clock_gettime(CLOCK_MONOTONIC, &s.stamp) != 0) {
    return 0;
  }
  return *s.value;
}

/* clock_gettime writes only the timespec, but the caller wrote into it, as a
   caller does into a header before a callee that fills the whole struct */
int FN_stored_first_member_header_only_callee_bad(void) {
  struct FmClock s;
  s.stamp.tv_sec = 0;
  if (clock_gettime(CLOCK_MONOTONIC, &s.stamp) != 0) {
    return 0;
  }
  return s.sample;
}

/* the address reaches the call through a variable, which is not followed */
int FP_first_member_through_variable_ok(void) {
  FmState s;
  s.Header.Type = 1;
  FmHdr* hp = &s.Header;
  if (fm_get_hdr(hp) < 0) {
    return 0;
  }
  return s.Buttons;
}

static void fill_through_header(FmState* ps) { fm_get_hdr(&ps->Header); }

/* the callee's unknown call does not reach the members of [s] it never saw */
int FP_first_member_in_callee_ok(void) {
  FmState s;
  s.Header.Type = 1;
  fill_through_header(&s);
  return s.Buttons;
}
