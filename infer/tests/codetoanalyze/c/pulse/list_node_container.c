/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stddef.h>
#include <stdlib.h>
#include <string.h>

// An allocated member of an intrusive list is often reachable only through
// the address of the list node embedded in it: the program gets the member
// back with container_of. The member and what it points to are not leaked
// while a live object outside the member links to that node through a field
// of the node's own struct, like the next of a struct link. Freed memory and
// dead stack slots keep nothing alive.

struct link {
  struct link* next;
  struct link* prev;
};

struct entry {
  struct link link;
  char* str;
};

struct owner {
  struct link entries;
};

static void link_init(struct link* head) {
  head->next = head;
  head->prev = head;
}

static void link_add_tail(struct link* node, struct link* head) {
  struct link* prev = head->prev;
  head->prev = node;
  node->next = head;
  node->prev = prev;
  prev->next = node;
}

static void link_del(struct link* node) {
  node->prev->next = node->next;
  node->next->prev = node->prev;
}

int add_entry_ok(struct owner* o, const char* s) {
  struct entry* e = malloc(sizeof(struct entry));
  if (!e) {
    return -1;
  }
  e->str = strdup(s);
  if (!e->str) {
    free(e);
    return -1;
  }
  link_add_tail(&e->link, &o->entries);
  return 0;
}

// the last field written is a pointer whose target is not reachable from
// here: the entry must still be found through its link
int add_entry_borrowed_string_ok(struct owner* o, char* s) {
  struct entry* e = malloc(sizeof(struct entry));
  if (!e) {
    return -1;
  }
  link_add_tail(&e->link, &o->entries);
  e->str = s;
  return 0;
}

// returns the address of the payload of the new entry, like the "append" of
// a JSON object returning the new value
char** append_entry(struct owner* o, const char* s) {
  struct entry* e = malloc(sizeof(struct entry));
  if (!e) {
    return NULL;
  }
  e->str = strdup(s);
  if (!e->str) {
    free(e);
    return NULL;
  }
  link_add_tail(&e->link, &o->entries);
  return &e->str;
}

// the string stays reachable through [o] after the returned pointer dies
int append_entry_drop_result_ok(struct owner* o, const char* s) {
  return append_entry(o, s) != NULL;
}

int append_two_entries_ok(struct owner* o, const char* s) {
  if (!append_entry(o, s)) {
    return 0;
  }
  return append_entry(o, s) != NULL;
}

void owner_destroy(struct owner* o);

// the unknown callee can walk the list and free the entries
int append_entry_then_destroy_owner_ok(struct owner* o, const char* s) {
  if (!append_entry(o, s)) {
    return 0;
  }
  owner_destroy(o);
  return 1;
}

static void link_add_after(struct link* node, struct link* pos) {
  node->next = pos->next;
  node->prev = pos;
  pos->next->prev = node;
  pos->next = node;
}

static int insert_after(struct link* pos, const char* s) {
  struct entry* e = malloc(sizeof(struct entry));
  if (!e) {
    return -1;
  }
  e->str = strdup(s);
  if (!e->str) {
    free(e);
    return -1;
  }
  link_add_after(&e->link, pos);
  return 0;
}

#define list_entry(ptr, type, member) \
  ((type*)((char*)(ptr) - (size_t)(&((type*)0)->member)))

// [p] is the payload of an entry of a list, as [append_entry] returns it: the
// entry, got back by pointer arithmetic, links to the new entry
int insert_entry_after_ok(char** p, const char* s) {
  return insert_after(&list_entry(p, struct entry, str)->link, s);
}

void link_into_local_list_bad(const char* s) {
  struct link local;
  link_init(&local);
  struct entry* e = malloc(sizeof(struct entry));
  if (!e) {
    return;
  }
  e->str = strdup(s);
  link_add_tail(&e->link, &local);
}

int overwrite_string_after_link_bad(struct owner* o, const char* s) {
  struct entry* e = malloc(sizeof(struct entry));
  if (!e) {
    return -1;
  }
  e->str = strdup(s);
  link_add_tail(&e->link, &o->entries);
  e->str = NULL;
  return 0;
}

int overwrite_returned_payload_bad(struct owner* o, const char* s) {
  char** p = append_entry(o, s);
  if (!p) {
    return 0;
  }
  *p = NULL;
  return 1;
}

char** make_detached_entry(const char* s) {
  struct entry* e = malloc(sizeof(struct entry));
  if (!e) {
    return NULL;
  }
  e->str = strdup(s);
  return &e->str;
}

int drop_detached_entry_bad(const char* s) {
  return make_detached_entry(s) != NULL;
}

struct counted {
  int ref;
  char* buf;
};

void opaque_counter_init(int* counter);

// only the address of a field escapes to the unknown callee: it cannot be
// assumed to free the block
void field_address_to_unknown_bad(void) {
  struct counted* c = malloc(sizeof(struct counted));
  if (!c) {
    return;
  }
  c->buf = malloc(16);
  opaque_counter_init(&c->ref);
}

// the head that links to the entry is freed
void link_then_free_head_bad(struct link* head, const char* s) {
  if (!head) {
    return;
  }
  struct entry* e = malloc(sizeof(struct entry));
  if (!e) {
    return;
  }
  e->str = strdup(s);
  link_add_tail(&e->link, head);
  free(head);
}

// the address of the head escapes but the head dies with the frame
void link_into_escaped_stack_head_bad(struct link** out, const char* s) {
  struct link head;
  link_init(&head);
  struct entry* e = malloc(sizeof(struct entry));
  if (!e) {
    return;
  }
  e->str = strdup(s);
  link_add_tail(&e->link, &head);
  *out = &head;
}

// nothing links to the node of the entry any more
void unlink_entry_bad(struct owner* o, const char* s) {
  struct entry* e = malloc(sizeof(struct entry));
  if (!e) {
    return;
  }
  e->str = strdup(s);
  link_add_tail(&e->link, &o->entries);
  link_del(&e->link);
}

struct view {
  int flags;
};

struct packet {
  char* str;
  struct view view;
};

int observe_view(struct view** slot);

int observe_view_direct(struct view* view);

// an embedded view lent to an unknown callee is no list node: the callee
// cannot be assumed to free the packet, whether it gets the view through a
// slot or directly
int lend_stored_view_bad(const char* s) {
  struct packet* p = malloc(sizeof(struct packet));
  if (!p) {
    return 0;
  }
  p->str = strdup(s);
  p->view.flags = 7;
  struct view* slot = &p->view;
  return observe_view(&slot);
}

int lend_view_bad(const char* s) {
  struct packet* p = malloc(sizeof(struct packet));
  if (!p) {
    return 0;
  }
  p->str = strdup(s);
  p->view.flags = 7;
  return observe_view_direct(&p->view);
}

struct ref {
  int* value;
};

struct record {
  char* str;
  int number;
  struct ref ref;
};

int observe_ref(struct ref** slot);

// a pointer between two fields of the same object is no link
int lend_self_ref_bad(const char* s) {
  struct record* r = malloc(sizeof(struct record));
  if (!r) {
    return 0;
  }
  r->str = strdup(s);
  r->number = 7;
  r->ref.value = &r->number;
  struct ref* slot = &r->ref;
  return observe_ref(&slot);
}

int observe_links(struct link** slot);

// a node linked to itself only is in no list
int lend_detached_node_bad(const char* s) {
  struct entry* e = malloc(sizeof(struct entry));
  if (!e) {
    return 0;
  }
  e->str = strdup(s);
  link_init(&e->link);
  struct link* slot = &e->link;
  return observe_links(&slot);
}

void observe_node(struct link* node);

// the node of the entry given directly is no licence to free the entry
void lend_node_of_local_list_bad(const char* s) {
  struct link local;
  link_init(&local);
  struct entry* e = malloc(sizeof(struct entry));
  if (!e) {
    return;
  }
  e->str = strdup(s);
  link_add_tail(&e->link, &local);
  observe_node(&e->link);
}

// the head is computed from a block that is freed: it dies with the block
void link_into_freed_arithmetic_head_bad(struct link** out, const char* s) {
  struct link* base = malloc(2 * sizeof(struct link));
  if (!base) {
    return;
  }
  struct entry* e = malloc(sizeof(struct entry));
  if (!e) {
    free(base);
    return;
  }
  e->str = strdup(s);
  struct link* head = base + 1;
  link_init(head);
  link_add_tail(&e->link, head);
  *out = head;
  free(base);
}

// the head is computed from an array that dies with the frame
void link_into_expired_arithmetic_head_bad(struct link** out, const char* s) {
  struct link heads[2];
  struct entry* e = malloc(sizeof(struct entry));
  if (!e) {
    return;
  }
  e->str = strdup(s);
  struct link* head = heads + 1;
  link_init(head);
  link_add_tail(&e->link, head);
  *out = head;
}

// the head is a field of a record that dies with the frame
void link_into_expired_member_head_bad(struct link** out, const char* s) {
  struct owner local;
  link_init(&local.entries);
  struct entry* e = malloc(sizeof(struct entry));
  if (!e) {
    return;
  }
  e->str = strdup(s);
  link_add_tail(&e->link, &local.entries);
  *out = &local.entries;
}

// the head is computed from a live array of heads
void link_into_arithmetic_head_ok(struct link* heads, const char* s) {
  struct entry* e = malloc(sizeof(struct entry));
  if (!e) {
    return;
  }
  e->str = strdup(s);
  link_add_tail(&e->link, heads + 1);
}

struct view_root {
  struct link* head;
  int tag;
};

void observe_root(struct view_root* root);

// the unknown callee gets a valid object pointing to a dead head: it cannot
// reach the entry through it
int lend_freed_arithmetic_head_bad(const char* s) {
  struct link* base = malloc(2 * sizeof(struct link));
  if (!base) {
    return 0;
  }
  struct entry* e = malloc(sizeof(struct entry));
  if (!e) {
    free(base);
    return 0;
  }
  e->str = strdup(s);
  struct link* head = base + 1;
  link_init(head);
  link_add_tail(&e->link, head);
  struct view_root root = {head, 1};
  free(base);
  observe_root(&root);
  return e->str != NULL;
}

struct item {
  int value;
  struct link link;
};

// makes [head] a list of the item alone
static int insert_item(struct link* head) {
  struct item* it = malloc(sizeof(struct item));
  if (!it) {
    return 0;
  }
  it->value = 1;
  head->next = head->prev = &it->link;
  it->link.next = it->link.prev = head;
  return 1;
}

// the caller gets the item back from its node and frees it
void insert_then_free_item_ok(void) {
  struct link head;
  if (!insert_item(&head)) {
    return;
  }
  struct item* it =
      (struct item*)((char*)head.next - offsetof(struct item, link));
  free(it);
  link_init(&head);
}

// same as base: an item that a callee links into a list of its caller
// carries no allocation obligation in the caller, so dropping it unfreed is
// not reported
void FN_insert_then_drop_item_bad(void) {
  struct link head;
  if (!insert_item(&head)) {
    return;
  }
  link_init(&head);
}

// same as base: the item freed through its node is not known to be the block
// allocated here
void FP_link_then_free_local_item_ok(void) {
  struct link head;
  link_init(&head);
  struct item* it = malloc(sizeof(struct item));
  if (!it) {
    return;
  }
  it->value = 1;
  link_add_tail(&it->link, &head);
  struct item* p =
      (struct item*)((char*)head.next - offsetof(struct item, link));
  link_init(&head);
  free(p);
}
