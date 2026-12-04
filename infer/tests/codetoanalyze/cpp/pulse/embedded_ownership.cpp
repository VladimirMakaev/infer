/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>

namespace embedded_ownership {

struct Link {
  Link* next;
};

struct Entry {
  Link retained;
  void* scratch;
};

struct ArrayEntry {
  Link retained[2];
  void* scratch;
};

void append(Link** head, Link* link) {
  link->next = *head;
  *head = link;
}

// The list owns the allocation containing its embedded link. Pointer contents
// on another field must not stop the search for that ownership transfer.
void parse_entry_ok(Link** head, void* scratch) {
  auto* entry = static_cast<Entry*>(std::malloc(sizeof(Entry)));
  if (!entry) {
    return;
  }
  entry->retained.next = nullptr;
  entry->scratch = scratch;
  append(head, &entry->retained);
}

void parse_array_entry_ok(Link** head, void* scratch) {
  auto* entry = static_cast<ArrayEntry*>(std::malloc(sizeof(ArrayEntry)));
  if (!entry) {
    return;
  }
  entry->retained[0].next = nullptr;
  entry->retained[1].next = nullptr;
  entry->scratch = scratch;
  append(head, &entry->retained[1]);
}

// Returning only a stored pointer retains its pointee, not this allocation.
void stored_pointee_bad(void** out, void* pointee) {
  auto* entry = static_cast<Entry*>(std::malloc(sizeof(Entry)));
  if (!entry) {
    return;
  }
  entry->retained.next = nullptr;
  entry->scratch = pointee;
  *out = entry->scratch;
}

void freed_entry_ok(void* scratch) {
  auto* entry = static_cast<Entry*>(std::malloc(sizeof(Entry)));
  if (!entry) {
    return;
  }
  entry->scratch = scratch;
  std::free(entry);
}

} // namespace embedded_ownership
