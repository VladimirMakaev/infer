/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A slot table that takes a free slot, else evicts the least recently used slot that is
// not pending. When the caller keeps fewer pending slots than there are slots, a full table
// always has a slot to evict.

namespace pending_slot_victim {

struct Slot {
  unsigned long key;
  bool inUse;
  bool pending;
  unsigned long lastUsed;
};

// 64 slots iterated through begin()/end() that have no body here, like a library container
// whose header is not translated: nothing ties the loop's trip count to the 64 slots.
struct OpaqueSlots {
  Slot slots[64];
  Slot* begin();
  Slot* end();
};

// At most 32 of the 64 slots are ever pending. Pulse leaves the loop after zero iterations
// (begin() == end()), where no candidate was found yet.
class BoundedOpaque {
  OpaqueSlots table;
  int pendingCount = 0;

  Slot* FP_find_or_add_ok(unsigned long key) {
    Slot* free = nullptr;
    Slot* leastRecent = nullptr;
    for (Slot& entry : table) {
      if (entry.inUse && entry.key == key) {
        return &entry;
      }
      if (!entry.inUse) {
        if (free == nullptr) {
          free = &entry;
        }
      } else if (!entry.pending &&
                 (leastRecent == nullptr || entry.lastUsed < leastRecent->lastUsed)) {
        leastRecent = &entry;
      }
    }
    Slot* victim = free != nullptr ? free : leastRecent;
    victim->key = key;
    victim->inUse = true;
    return victim;
  }

 public:
  bool add_pending(unsigned long key) {
    Slot* entry = FP_find_or_add_ok(key);
    if (entry->pending || pendingCount == 32) {
      return entry->pending;
    }
    entry->pending = true;
    pendingCount++;
    return true;
  }
};

// Every slot can become pending, so the 65th key has nothing to evict.
class UncappedOpaque {
  OpaqueSlots table;

  Slot* find_or_add_bad(unsigned long key) {
    Slot* free = nullptr;
    Slot* leastRecent = nullptr;
    for (Slot& entry : table) {
      if (entry.inUse && entry.key == key) {
        return &entry;
      }
      if (!entry.inUse) {
        if (free == nullptr) {
          free = &entry;
        }
      } else if (!entry.pending &&
                 (leastRecent == nullptr || entry.lastUsed < leastRecent->lastUsed)) {
        leastRecent = &entry;
      }
    }
    Slot* victim = free != nullptr ? free : leastRecent;
    victim->key = key;
    victim->inUse = true;
    return victim;
  }

 public:
  void add_pending(unsigned long key) { find_or_add_bad(key)->pending = true; }
};

// Two slots, both of which can become pending: the third key has nothing to evict.
class UncappedPair {
  Slot slots[2];

  Slot* find_or_add_bad(unsigned long key) {
    Slot* free = nullptr;
    Slot* leastRecent = nullptr;
    for (Slot& entry : slots) {
      if (entry.inUse && entry.key == key) {
        return &entry;
      }
      if (!entry.inUse) {
        if (free == nullptr) {
          free = &entry;
        }
      } else if (!entry.pending &&
                 (leastRecent == nullptr || entry.lastUsed < leastRecent->lastUsed)) {
        leastRecent = &entry;
      }
    }
    Slot* victim = free != nullptr ? free : leastRecent;
    victim->key = key;
    victim->inUse = true;
    return victim;
  }

 public:
  void add_pending(unsigned long key) { find_or_add_bad(key)->pending = true; }
};

// At most one of the two slots is ever pending. The search is analysed on its own, without
// the bound that add_pending keeps on the pending count.
class BoundedPair {
  Slot slots[2];
  int pendingCount = 0;

  Slot* FP_find_or_add_ok(unsigned long key) {
    Slot* free = nullptr;
    Slot* leastRecent = nullptr;
    for (Slot& entry : slots) {
      if (entry.inUse && entry.key == key) {
        return &entry;
      }
      if (!entry.inUse) {
        if (free == nullptr) {
          free = &entry;
        }
      } else if (!entry.pending &&
                 (leastRecent == nullptr || entry.lastUsed < leastRecent->lastUsed)) {
        leastRecent = &entry;
      }
    }
    Slot* victim = free != nullptr ? free : leastRecent;
    victim->key = key;
    victim->inUse = true;
    return victim;
  }

 public:
  bool add_pending(unsigned long key) {
    Slot* entry = FP_find_or_add_ok(key);
    if (entry->pending || pendingCount == 1) {
      return entry->pending;
    }
    entry->pending = true;
    pendingCount++;
    return true;
  }
};

// 64 slots in a plain array, every one of which can become pending. The loop exits only
// after 64 iterations, beyond the iterations Pulse explores, so the code after it is never
// reached.
class UncappedArray {
  Slot slots[64];

  Slot* FN_find_or_add_bad(unsigned long key) {
    Slot* free = nullptr;
    Slot* leastRecent = nullptr;
    for (Slot& entry : slots) {
      if (entry.inUse && entry.key == key) {
        return &entry;
      }
      if (!entry.inUse) {
        if (free == nullptr) {
          free = &entry;
        }
      } else if (!entry.pending &&
                 (leastRecent == nullptr || entry.lastUsed < leastRecent->lastUsed)) {
        leastRecent = &entry;
      }
    }
    Slot* victim = free != nullptr ? free : leastRecent;
    victim->key = key;
    victim->inUse = true;
    return victim;
  }

 public:
  void add_pending(unsigned long key) { FN_find_or_add_bad(key)->pending = true; }
};

} // namespace pending_slot_victim
