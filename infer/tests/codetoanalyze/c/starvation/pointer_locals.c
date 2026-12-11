/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Locks taken through a local pointer: a copy of a parameter, a cast of a void * parameter or field,
// or the container of a member found with container_of. Each case has structs of its own, since a
// deadlock is reported once per file and pair of fields.

struct FakeMut {
  int blah;
};
void pthread_mutex_lock(struct FakeMut*);
void pthread_mutex_unlock(struct FakeMut*);
void* malloc(unsigned long);

#define container_of(ptr, type, member) \
  ((type*)((char*)(ptr) - __builtin_offsetof(type, member)))

// the form with a void * temporary and void * arithmetic
#define container_of_void(ptr, type, member)              \
  ({                                                      \
    void* __mptr = (void*)(ptr);                          \
    ((type*)(__mptr - __builtin_offsetof(type, member))); \
  })

struct PtrLink {
  struct PtrLink* next;
};

// control: the locks of a parameter
struct ParamPair {
  struct FakeMut a;
  struct FakeMut b;
};

void param_ab_bad(struct ParamPair* p) {
  pthread_mutex_lock(&p->a);
  pthread_mutex_lock(&p->b);
  pthread_mutex_unlock(&p->b);
  pthread_mutex_unlock(&p->a);
}

void param_ba_bad(struct ParamPair* p) {
  pthread_mutex_lock(&p->b);
  pthread_mutex_lock(&p->a);
  pthread_mutex_unlock(&p->a);
  pthread_mutex_unlock(&p->b);
}

// a typed local copy of a parameter
struct CopyPair {
  struct FakeMut a;
  struct FakeMut b;
};

void copy_ab_bad(struct CopyPair* p) {
  struct CopyPair* s = p;
  pthread_mutex_lock(&s->a);
  pthread_mutex_lock(&s->b);
  pthread_mutex_unlock(&s->b);
  pthread_mutex_unlock(&s->a);
}

void copy_ba_bad(struct CopyPair* p) {
  struct CopyPair* s = p;
  pthread_mutex_lock(&s->b);
  pthread_mutex_lock(&s->a);
  pthread_mutex_unlock(&s->a);
  pthread_mutex_unlock(&s->b);
}

// a void * parameter, cast or converted into a local
struct CastPair {
  struct FakeMut a;
  struct FakeMut b;
};

void cast_ab_bad(void* priv) {
  struct CastPair* s = (struct CastPair*)priv;
  pthread_mutex_lock(&s->a);
  pthread_mutex_lock(&s->b);
  pthread_mutex_unlock(&s->b);
  pthread_mutex_unlock(&s->a);
}

void cast_ba_bad(void* priv) {
  struct CastPair* s = priv;
  pthread_mutex_lock(&s->b);
  pthread_mutex_lock(&s->a);
  pthread_mutex_unlock(&s->a);
  pthread_mutex_unlock(&s->b);
}

// control: a void * parameter cast in the lock argument
struct InlineCastPair {
  struct FakeMut a;
  struct FakeMut b;
};

void inline_cast_ab_bad(void* priv) {
  pthread_mutex_lock(&((struct InlineCastPair*)priv)->a);
  pthread_mutex_lock(&((struct InlineCastPair*)priv)->b);
  pthread_mutex_unlock(&((struct InlineCastPair*)priv)->b);
  pthread_mutex_unlock(&((struct InlineCastPair*)priv)->a);
}

void inline_cast_ba_bad(struct InlineCastPair* p) {
  pthread_mutex_lock(&p->b);
  pthread_mutex_lock(&p->a);
  pthread_mutex_unlock(&p->a);
  pthread_mutex_unlock(&p->b);
}

// private data kept in a void * field
struct FieldPair {
  struct FakeMut a;
  struct FakeMut b;
};

struct PrivHandle {
  int flags;
  void* private_data;
};

void field_ab_bad(struct PrivHandle* h) {
  struct FieldPair* s = h->private_data;
  pthread_mutex_lock(&s->a);
  pthread_mutex_lock(&s->b);
  pthread_mutex_unlock(&s->b);
  pthread_mutex_unlock(&s->a);
}

void field_ba_bad(struct FieldPair* p) {
  pthread_mutex_lock(&p->b);
  pthread_mutex_lock(&p->a);
  pthread_mutex_unlock(&p->a);
  pthread_mutex_unlock(&p->b);
}

// private data reached from a global
struct GlobalFieldPair {
  struct FakeMut a;
  struct FakeMut b;
};

struct PrivHandle global_handle;

void global_field_ab_bad() {
  struct GlobalFieldPair* s = global_handle.private_data;
  pthread_mutex_lock(&s->a);
  pthread_mutex_lock(&s->b);
  pthread_mutex_unlock(&s->b);
  pthread_mutex_unlock(&s->a);
}

void global_field_ba_bad() {
  struct GlobalFieldPair* s = global_handle.private_data;
  pthread_mutex_lock(&s->b);
  pthread_mutex_lock(&s->a);
  pthread_mutex_unlock(&s->a);
  pthread_mutex_unlock(&s->b);
}

// the container of a member, as in a callback given the member
struct CofPair {
  struct FakeMut a;
  struct FakeMut b;
  struct PtrLink link;
};

void cof_ab_bad(struct PtrLink* l) {
  struct CofPair* s = container_of(l, struct CofPair, link);
  pthread_mutex_lock(&s->a);
  pthread_mutex_lock(&s->b);
  pthread_mutex_unlock(&s->b);
  pthread_mutex_unlock(&s->a);
}

void cof_ba_bad(struct CofPair* p) {
  pthread_mutex_lock(&p->b);
  pthread_mutex_lock(&p->a);
  pthread_mutex_unlock(&p->a);
  pthread_mutex_unlock(&p->b);
}

struct VoidCofPair {
  struct FakeMut a;
  struct FakeMut b;
  struct PtrLink link;
};

void void_cof_ab_bad(struct PtrLink* l) {
  struct VoidCofPair* s = container_of_void(l, struct VoidCofPair, link);
  pthread_mutex_lock(&s->a);
  pthread_mutex_lock(&s->b);
  pthread_mutex_unlock(&s->b);
  pthread_mutex_unlock(&s->a);
}

void void_cof_ba_bad(struct PtrLink* l) {
  struct VoidCofPair* s = container_of_void(l, struct VoidCofPair, link);
  pthread_mutex_lock(&s->b);
  pthread_mutex_lock(&s->a);
  pthread_mutex_unlock(&s->a);
  pthread_mutex_unlock(&s->b);
}

// the locks of a struct inside the container
struct InnerLocks {
  struct FakeMut first;
  struct FakeMut second;
};

struct OuterLink {
  struct InnerLocks inner;
  struct PtrLink link;
};

void outer_first_second_bad(struct PtrLink* l) {
  struct OuterLink* o = container_of(l, struct OuterLink, link);
  pthread_mutex_lock(&o->inner.first);
  pthread_mutex_lock(&o->inner.second);
  pthread_mutex_unlock(&o->inner.second);
  pthread_mutex_unlock(&o->inner.first);
}

void inner_second_first_bad(struct InnerLocks* i) {
  pthread_mutex_lock(&i->second);
  pthread_mutex_lock(&i->first);
  pthread_mutex_unlock(&i->first);
  pthread_mutex_unlock(&i->second);
}

// control: a global, then a callee locking its typed parameter
struct CallPair {
  struct FakeMut a;
};

struct FakeMut call_g;

static void call_lock_a(struct CallPair* s) {
  pthread_mutex_lock(&s->a);
  pthread_mutex_unlock(&s->a);
}

void call_ag_bad(struct CallPair* s) {
  pthread_mutex_lock(&s->a);
  pthread_mutex_lock(&call_g);
  pthread_mutex_unlock(&call_g);
  pthread_mutex_unlock(&s->a);
}

void call_ga_bad(struct CallPair* s) {
  pthread_mutex_lock(&call_g);
  call_lock_a(s);
  pthread_mutex_unlock(&call_g);
}

// a global, then a callee given a container_of
struct CofArgPair {
  struct FakeMut a;
  struct PtrLink link;
};

struct FakeMut cof_arg_g;

static void cof_arg_lock_a(struct CofArgPair* s) {
  pthread_mutex_lock(&s->a);
  pthread_mutex_unlock(&s->a);
}

void cof_arg_ag_bad(struct CofArgPair* s) {
  pthread_mutex_lock(&s->a);
  pthread_mutex_lock(&cof_arg_g);
  pthread_mutex_unlock(&cof_arg_g);
  pthread_mutex_unlock(&s->a);
}

void cof_arg_ga_bad(struct PtrLink* l) {
  pthread_mutex_lock(&cof_arg_g);
  cof_arg_lock_a(container_of(l, struct CofArgPair, link));
  pthread_mutex_unlock(&cof_arg_g);
}

// a global, then a callee given a local set by container_of
struct CofLocalArgPair {
  struct FakeMut a;
  struct PtrLink link;
};

struct FakeMut cof_local_arg_g;

static void cof_local_arg_lock_a(struct CofLocalArgPair* s) {
  pthread_mutex_lock(&s->a);
  pthread_mutex_unlock(&s->a);
}

void cof_local_arg_ag_bad(struct CofLocalArgPair* s) {
  pthread_mutex_lock(&s->a);
  pthread_mutex_lock(&cof_local_arg_g);
  pthread_mutex_unlock(&cof_local_arg_g);
  pthread_mutex_unlock(&s->a);
}

void cof_local_arg_ga_bad(struct PtrLink* l) {
  struct CofLocalArgPair* s = container_of(l, struct CofLocalArgPair, link);
  pthread_mutex_lock(&cof_local_arg_g);
  cof_local_arg_lock_a(s);
  pthread_mutex_unlock(&cof_local_arg_g);
}

// a global, then a callee given private data from a void * field
struct FieldArgPair {
  struct FakeMut a;
};

struct FakeMut field_arg_g;

static void field_arg_lock_a(struct FieldArgPair* s) {
  pthread_mutex_lock(&s->a);
  pthread_mutex_unlock(&s->a);
}

void field_arg_ag_bad(struct FieldArgPair* s) {
  pthread_mutex_lock(&s->a);
  pthread_mutex_lock(&field_arg_g);
  pthread_mutex_unlock(&field_arg_g);
  pthread_mutex_unlock(&s->a);
}

void field_arg_ga_bad(struct PrivHandle* h) {
  pthread_mutex_lock(&field_arg_g);
  field_arg_lock_a(h->private_data);
  pthread_mutex_unlock(&field_arg_g);
}

// declared non-recursive in .inferconfig
struct ConfiguredMutex {
  int state;
};
void configured_mutex_lock(struct ConfiguredMutex*);
void configured_mutex_unlock(struct ConfiguredMutex*);

struct LinkedDevice {
  struct ConfiguredMutex mutex;
  struct PtrLink link;
};

void relock_container_bad(struct PtrLink* l) {
  struct LinkedDevice* d = container_of(l, struct LinkedDevice, link);
  configured_mutex_lock(&d->mutex);
  configured_mutex_lock(&d->mutex);
  configured_mutex_unlock(&d->mutex);
  configured_mutex_unlock(&d->mutex);
}

// the containers of two members may be two objects
void lock_two_containers_ok(struct PtrLink* l1, struct PtrLink* l2) {
  struct LinkedDevice* d1 = container_of(l1, struct LinkedDevice, link);
  struct LinkedDevice* d2 = container_of(l2, struct LinkedDevice, link);
  configured_mutex_lock(&d1->mutex);
  configured_mutex_lock(&d2->mutex);
  configured_mutex_unlock(&d2->mutex);
  configured_mutex_unlock(&d1->mutex);
}

// a fresh object is not shared with another thread yet
struct FreshPair {
  struct FakeMut a;
  struct FakeMut b;
};

void fresh_ab_ok() {
  struct FreshPair* s = malloc(sizeof(struct FreshPair));
  pthread_mutex_lock(&s->a);
  pthread_mutex_lock(&s->b);
  pthread_mutex_unlock(&s->b);
  pthread_mutex_unlock(&s->a);
}

void fresh_ba_ok(struct FreshPair* p) {
  pthread_mutex_lock(&p->b);
  pthread_mutex_lock(&p->a);
  pthread_mutex_unlock(&p->a);
  pthread_mutex_unlock(&p->b);
}

// set once, after a null initialiser
struct NullInitPair {
  struct FakeMut a;
  struct FakeMut b;
};

void null_init_ab_bad(void* priv) {
  struct NullInitPair* s = 0;
  s = priv;
  pthread_mutex_lock(&s->a);
  pthread_mutex_lock(&s->b);
  pthread_mutex_unlock(&s->b);
  pthread_mutex_unlock(&s->a);
}

void null_init_ba_bad(struct NullInitPair* p) {
  pthread_mutex_lock(&p->b);
  pthread_mutex_lock(&p->a);
  pthread_mutex_unlock(&p->a);
  pthread_mutex_unlock(&p->b);
}

// set to a fresh object after the copy of the parameter
struct ReassignedPair {
  struct FakeMut a;
  struct FakeMut b;
};

void reassigned_ab_ok(struct ReassignedPair* p) {
  struct ReassignedPair* s = p;
  s = malloc(sizeof(struct ReassignedPair));
  pthread_mutex_lock(&s->a);
  pthread_mutex_lock(&s->b);
  pthread_mutex_unlock(&s->b);
  pthread_mutex_unlock(&s->a);
}

void reassigned_ba_ok(struct ReassignedPair* p) {
  pthread_mutex_lock(&p->b);
  pthread_mutex_lock(&p->a);
  pthread_mutex_unlock(&p->a);
  pthread_mutex_unlock(&p->b);
}

// set to a fresh object through its address
struct EscapedPair {
  struct FakeMut a;
  struct FakeMut b;
};

static void replace_with_copy(struct EscapedPair** s) {
  struct EscapedPair* copy = malloc(sizeof(struct EscapedPair));
  *copy = **s;
  *s = copy;
}

void escaped_ab_ok(struct EscapedPair* p) {
  struct EscapedPair* s = p;
  replace_with_copy(&s);
  pthread_mutex_lock(&s->a);
  pthread_mutex_lock(&s->b);
  pthread_mutex_unlock(&s->b);
  pthread_mutex_unlock(&s->a);
}

void escaped_ba_ok(struct EscapedPair* p) {
  pthread_mutex_lock(&p->b);
  pthread_mutex_lock(&p->a);
  pthread_mutex_unlock(&p->a);
  pthread_mutex_unlock(&p->b);
}

// a list cursor holds another object on each pass of the loop, and is not followed
struct CursorBucket {
  struct FakeMut lock;
  struct PtrLink head;
};

struct CursorElem {
  struct FakeMut lock;
  struct PtrLink node;
};

void FN_bucket_then_elements_bad(struct CursorBucket* b) {
  pthread_mutex_lock(&b->lock);
  for (struct CursorElem* e = container_of(b->head.next, struct CursorElem, node);
       &e->node != &b->head;
       e = container_of(e->node.next, struct CursorElem, node)) {
    pthread_mutex_lock(&e->lock);
    pthread_mutex_unlock(&e->lock);
  }
  pthread_mutex_unlock(&b->lock);
}

void FN_element_then_bucket_bad(struct CursorElem* e, struct CursorBucket* b) {
  pthread_mutex_lock(&e->lock);
  pthread_mutex_lock(&b->lock);
  pthread_mutex_unlock(&b->lock);
  pthread_mutex_unlock(&e->lock);
}

// container_of written in the lock argument is not recognised
struct InlineCofPair {
  struct FakeMut a;
  struct FakeMut b;
  struct PtrLink link;
};

void FN_inline_cof_ab_bad(struct PtrLink* l) {
  pthread_mutex_lock(&container_of(l, struct InlineCofPair, link)->a);
  pthread_mutex_lock(&container_of(l, struct InlineCofPair, link)->b);
  pthread_mutex_unlock(&container_of(l, struct InlineCofPair, link)->b);
  pthread_mutex_unlock(&container_of(l, struct InlineCofPair, link)->a);
}

void FN_inline_cof_ba_bad(struct InlineCofPair* p) {
  pthread_mutex_lock(&p->b);
  pthread_mutex_lock(&p->a);
  pthread_mutex_unlock(&p->a);
  pthread_mutex_unlock(&p->b);
}

// nor is the container returned by a helper
struct HelperPair {
  struct FakeMut a;
  struct FakeMut b;
  struct PtrLink link;
};

static struct HelperPair* to_helper_pair(struct PtrLink* l) {
  return container_of(l, struct HelperPair, link);
}

void FN_helper_cof_ab_bad(struct PtrLink* l) {
  struct HelperPair* s = to_helper_pair(l);
  pthread_mutex_lock(&s->a);
  pthread_mutex_lock(&s->b);
  pthread_mutex_unlock(&s->b);
  pthread_mutex_unlock(&s->a);
}

void FN_helper_cof_ba_bad(struct HelperPair* p) {
  pthread_mutex_lock(&p->b);
  pthread_mutex_lock(&p->a);
  pthread_mutex_unlock(&p->a);
  pthread_mutex_unlock(&p->b);
}

// a pointer read from a global that is set again: the copy keeps the old object
struct GlobalCell {
  struct ConfiguredMutex mutex;
};

struct GlobalCell old_global_cell;
struct GlobalCell new_global_cell;
struct GlobalCell* current_global_cell;

void stale_global_copy_ok() {
  current_global_cell = &old_global_cell;
  struct GlobalCell* saved = current_global_cell;
  current_global_cell = &new_global_cell;
  configured_mutex_lock(&saved->mutex);
  configured_mutex_lock(&current_global_cell->mutex);
  configured_mutex_unlock(&current_global_cell->mutex);
  configured_mutex_unlock(&saved->mutex);
}

struct SlotCell {
  struct ConfiguredMutex mutex;
};

struct SlotCell first_slot_cell;
struct SlotCell second_slot_cell;
struct SlotCell* current_slot;

// the unlock through the copy releases the first cell, not the one locked twice
void stale_global_copy_relock_bad() {
  current_slot = &first_slot_cell;
  struct SlotCell* saved = current_slot;
  configured_mutex_lock(&first_slot_cell.mutex);
  current_slot = &second_slot_cell;
  configured_mutex_lock(&current_slot->mutex);
  configured_mutex_unlock(&saved->mutex);
  configured_mutex_lock(&current_slot->mutex);
  configured_mutex_unlock(&current_slot->mutex);
  configured_mutex_unlock(&current_slot->mutex);
  configured_mutex_unlock(&first_slot_cell.mutex);
}

// a pointer read from a field that another pointer, or a callee, sets again
struct FieldCell {
  struct ConfiguredMutex mutex;
};

void stale_field_copy_alias_ok(struct PrivHandle* h,
                               struct PrivHandle* other,
                               struct FieldCell* fresh) {
  struct FieldCell* saved = h->private_data;
  other->private_data = fresh;
  struct FieldCell* now = h->private_data;
  configured_mutex_lock(&saved->mutex);
  configured_mutex_lock(&now->mutex);
  configured_mutex_unlock(&now->mutex);
  configured_mutex_unlock(&saved->mutex);
}

struct CalleeFieldCell {
  struct ConfiguredMutex mutex;
};

static void set_private_data(struct PrivHandle* h, void* data) {
  h->private_data = data;
}

void stale_field_copy_callee_ok(struct PrivHandle* h,
                                struct CalleeFieldCell* fresh) {
  struct CalleeFieldCell* saved = h->private_data;
  set_private_data(h, fresh);
  struct CalleeFieldCell* now = h->private_data;
  configured_mutex_lock(&saved->mutex);
  configured_mutex_lock(&now->mutex);
  configured_mutex_unlock(&now->mutex);
  configured_mutex_unlock(&saved->mutex);
}

// so a pointer read from a field is not followed when a call may set the field
struct CallFieldPair {
  struct FakeMut a;
  struct FakeMut b;
};

static void touch_handle(struct PrivHandle* h) { h->flags++; }

void FN_field_copy_across_call_ab_bad(struct PrivHandle* h) {
  struct CallFieldPair* s = h->private_data;
  touch_handle(h);
  pthread_mutex_lock(&s->a);
  pthread_mutex_lock(&s->b);
  pthread_mutex_unlock(&s->b);
  pthread_mutex_unlock(&s->a);
}

void FN_field_copy_across_call_ba_bad(struct CallFieldPair* p) {
  pthread_mutex_lock(&p->b);
  pthread_mutex_lock(&p->a);
  pthread_mutex_unlock(&p->a);
  pthread_mutex_unlock(&p->b);
}

// two cells at different offsets from one pointer
struct OffsetCell {
  struct ConfiguredMutex mutex;
};

// end points just past two cells of 4 bytes in one allocation
void distinct_offsets_ok(unsigned char* end) {
  struct OffsetCell* first = (struct OffsetCell*)(end - 8);
  struct OffsetCell* second = (struct OffsetCell*)(end - 4);
  configured_mutex_lock(&first->mutex);
  configured_mutex_lock(&second->mutex);
  configured_mutex_unlock(&second->mutex);
  configured_mutex_unlock(&first->mutex);
}

struct CalleeOffsetCell {
  struct ConfiguredMutex mutex;
};

static void lock_offset_cell(struct CalleeOffsetCell* cell) {
  configured_mutex_lock(&cell->mutex);
  configured_mutex_unlock(&cell->mutex);
}

void distinct_offsets_in_callee_ok(unsigned char* end) {
  struct CalleeOffsetCell* first = (struct CalleeOffsetCell*)(end - 8);
  configured_mutex_lock(&first->mutex);
  lock_offset_cell((struct CalleeOffsetCell*)(end - 4));
  configured_mutex_unlock(&first->mutex);
}

// the containers of two embedded members of one owner are two objects
struct OwnedEntry {
  struct FakeMut first;
  struct FakeMut second;
  struct PtrLink entry_link;
};

struct EntryOwner {
  struct OwnedEntry left;
  struct OwnedEntry right;
};

void left_entry_first_second_ok(struct EntryOwner* owner) {
  struct OwnedEntry* entry =
      container_of(&owner->left.entry_link, struct OwnedEntry, entry_link);
  pthread_mutex_lock(&entry->first);
  pthread_mutex_lock(&entry->second);
  pthread_mutex_unlock(&entry->second);
  pthread_mutex_unlock(&entry->first);
}

void right_entry_second_first_ok(struct EntryOwner* owner) {
  struct OwnedEntry* entry =
      container_of(&owner->right.entry_link, struct OwnedEntry, entry_link);
  pthread_mutex_lock(&entry->second);
  pthread_mutex_lock(&entry->first);
  pthread_mutex_unlock(&entry->first);
  pthread_mutex_unlock(&entry->second);
}

// control: the container of an embedded member against an entry parameter
struct ControlEntry {
  struct FakeMut first;
  struct FakeMut second;
  struct PtrLink entry_link;
};

struct ControlOwner {
  struct ControlEntry left;
  struct ControlEntry right;
};

void owned_entry_first_second_bad(struct ControlOwner* owner) {
  struct ControlEntry* entry =
      container_of(&owner->left.entry_link, struct ControlEntry, entry_link);
  pthread_mutex_lock(&entry->first);
  pthread_mutex_lock(&entry->second);
  pthread_mutex_unlock(&entry->second);
  pthread_mutex_unlock(&entry->first);
}

void entry_second_first_bad(struct ControlEntry* entry) {
  pthread_mutex_lock(&entry->second);
  pthread_mutex_lock(&entry->first);
  pthread_mutex_unlock(&entry->first);
  pthread_mutex_unlock(&entry->second);
}

// the container a callee finds from an embedded member of its caller's object
struct CalleeEntry {
  struct FakeMut first;
  struct FakeMut second;
  struct PtrLink entry_link;
};

struct CalleeOwner {
  struct CalleeEntry left;
  struct CalleeEntry right;
};

static void lock_callee_entry_first(struct PtrLink* l) {
  struct CalleeEntry* entry = container_of(l, struct CalleeEntry, entry_link);
  pthread_mutex_lock(&entry->first);
  pthread_mutex_unlock(&entry->first);
}

void right_second_then_left_first_ok(struct CalleeOwner* owner) {
  pthread_mutex_lock(&owner->right.second);
  lock_callee_entry_first(&owner->left.entry_link);
  pthread_mutex_unlock(&owner->right.second);
}

void right_first_then_second_ok(struct CalleeOwner* owner) {
  pthread_mutex_lock(&owner->right.first);
  pthread_mutex_lock(&owner->right.second);
  pthread_mutex_unlock(&owner->right.second);
  pthread_mutex_unlock(&owner->right.first);
}

// control: that container is the caller's own member object
struct CalleeControlEntry {
  struct FakeMut first;
  struct FakeMut second;
  struct PtrLink entry_link;
};

struct CalleeControlOwner {
  struct CalleeControlEntry left;
  struct CalleeControlEntry right;
};

static void lock_callee_control_first(struct PtrLink* l) {
  struct CalleeControlEntry* entry =
      container_of(l, struct CalleeControlEntry, entry_link);
  pthread_mutex_lock(&entry->first);
  pthread_mutex_unlock(&entry->first);
}

void left_second_then_callee_first_bad(struct CalleeControlOwner* owner) {
  pthread_mutex_lock(&owner->left.second);
  lock_callee_control_first(&owner->left.entry_link);
  pthread_mutex_unlock(&owner->left.second);
}

void left_first_then_second_bad(struct CalleeControlOwner* owner) {
  pthread_mutex_lock(&owner->left.first);
  pthread_mutex_lock(&owner->left.second);
  pthread_mutex_unlock(&owner->left.second);
  pthread_mutex_unlock(&owner->left.first);
}

// a store into an array a local holds writes nothing a pointer read from a field could be
struct LocalArrayPair {
  struct FakeMut a;
  struct FakeMut b;
};

void local_array_field_ab_bad(struct PrivHandle* h, int n) {
  int scratch[2];
  scratch[n & 1] = n;
  struct LocalArrayPair* s = h->private_data;
  pthread_mutex_lock(&s->a);
  pthread_mutex_lock(&s->b);
  pthread_mutex_unlock(&s->b);
  pthread_mutex_unlock(&s->a);
}

void local_array_field_ba_bad(struct LocalArrayPair* p) {
  pthread_mutex_lock(&p->b);
  pthread_mutex_lock(&p->a);
  pthread_mutex_unlock(&p->a);
  pthread_mutex_unlock(&p->b);
}

// a store into an element of a global array may set what a pointer to a pointer reads
struct GlobalArrayCell {
  struct ConfiguredMutex mutex;
};

struct GlobalArrayCell* global_cell_slots[2];

// slot points into global_cell_slots
void global_array_slot_relock_bad(struct GlobalArrayCell** slot,
                                  struct GlobalArrayCell* first,
                                  struct GlobalArrayCell* second) {
  struct GlobalArrayCell* saved = *slot;
  configured_mutex_lock(&first->mutex);
  global_cell_slots[0] = second;
  configured_mutex_lock(&(*slot)->mutex);
  configured_mutex_unlock(&saved->mutex);
  configured_mutex_lock(&(*slot)->mutex);
  configured_mutex_unlock(&(*slot)->mutex);
  configured_mutex_unlock(&(*slot)->mutex);
  configured_mutex_unlock(&first->mutex);
}

// a pointer read from a global that code elsewhere holds the address of, so that a store through
// a pointer may set it again
struct PublishedSlotCell {
  struct ConfiguredMutex mutex;
};

struct PublishedSlotCell first_published_cell;
struct PublishedSlotCell second_published_cell;
struct PublishedSlotCell* published_slot = &first_published_cell;
struct PublishedSlotCell** published_slot_alias = &published_slot;

// the unlock through the copy releases the first cell, not the one locked twice
void published_global_copy_relock_bad() {
  struct PublishedSlotCell* saved = published_slot;
  configured_mutex_lock(&first_published_cell.mutex);
  *published_slot_alias = &second_published_cell;
  configured_mutex_lock(&published_slot->mutex);
  configured_mutex_unlock(&saved->mutex);
  configured_mutex_lock(&published_slot->mutex);
  configured_mutex_unlock(&published_slot->mutex);
  configured_mutex_unlock(&published_slot->mutex);
  configured_mutex_unlock(&first_published_cell.mutex);
}

// a pointer read through a pointer to a pointer, which a store through it sets again
struct DerefSlotCell {
  struct ConfiguredMutex mutex;
};

void deref_slot_copy_relock_bad(struct DerefSlotCell** slot,
                                struct DerefSlotCell* first,
                                struct DerefSlotCell* second) {
  *slot = first;
  struct DerefSlotCell* saved = *slot;
  configured_mutex_lock(&first->mutex);
  *slot = second;
  configured_mutex_lock(&(*slot)->mutex);
  configured_mutex_unlock(&saved->mutex);
  configured_mutex_lock(&(*slot)->mutex);
  configured_mutex_unlock(&(*slot)->mutex);
  configured_mutex_unlock(&(*slot)->mutex);
  configured_mutex_unlock(&first->mutex);
}

// the layout of a packed struct is not known, so the container of its member is not named: the
// containers of two members of one owner are not taken for one object
struct PackedEntry {
  struct FakeMut first;
  struct FakeMut second;
  unsigned char tag;
  struct PtrLink entry_link;
} __attribute__((packed));

struct PackedOwner {
  struct PackedEntry left;
  struct PackedEntry right;
};

void packed_left_first_second_ok(struct PackedOwner* owner) {
  struct PackedEntry* entry =
      container_of(&owner->left.entry_link, struct PackedEntry, entry_link);
  pthread_mutex_lock(&entry->first);
  pthread_mutex_lock(&entry->second);
  pthread_mutex_unlock(&entry->second);
  pthread_mutex_unlock(&entry->first);
}

void packed_right_second_first_ok(struct PackedOwner* owner) {
  struct PackedEntry* entry =
      container_of(&owner->right.entry_link, struct PackedEntry, entry_link);
  pthread_mutex_lock(&entry->second);
  pthread_mutex_lock(&entry->first);
  pthread_mutex_unlock(&entry->first);
  pthread_mutex_unlock(&entry->second);
}

// nor against an entry parameter, as in the unpacked owned_entry_first_second_bad
struct PackedControlEntry {
  struct FakeMut first;
  struct FakeMut second;
  unsigned char tag;
  struct PtrLink entry_link;
} __attribute__((packed));

struct PackedControlOwner {
  struct PackedControlEntry left;
  struct PackedControlEntry right;
};

void FN_packed_entry_first_second_bad(struct PackedControlOwner* owner) {
  struct PackedControlEntry* entry =
      container_of(&owner->left.entry_link, struct PackedControlEntry, entry_link);
  pthread_mutex_lock(&entry->first);
  pthread_mutex_lock(&entry->second);
  pthread_mutex_unlock(&entry->second);
  pthread_mutex_unlock(&entry->first);
}

void FN_packed_entry_second_first_bad(struct PackedControlEntry* entry) {
  pthread_mutex_lock(&entry->second);
  pthread_mutex_lock(&entry->first);
  pthread_mutex_unlock(&entry->first);
  pthread_mutex_unlock(&entry->second);
}
