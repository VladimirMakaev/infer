/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Seven independent flags make 128 paths, more than the disjunct limit keeps.
// Whether the path that takes ownership of the parameter is among the ones
// kept depends on which combination of flags selects it.

#include <memory>
#include <utility>
#include <vector>

namespace dropped_paths {

struct Item {
  int x;
};

void use(const Item& item);

void consume(int v);

struct Flags {
  int f0, f1, f2, f3, f4, f5, f6;
};

int combine_flags(const Flags& c) {
  int acc = 0;
  if (c.f0 != 0)
    acc |= 1;
  if (c.f1 != 0)
    acc |= 2;
  if (c.f2 != 0)
    acc |= 4;
  if (c.f3 != 0)
    acc |= 8;
  if (c.f4 != 0)
    acc |= 16;
  if (c.f5 != 0)
    acc |= 32;
  if (c.f6 != 0)
    acc |= 64;
  return acc;
}

void observe(const std::shared_ptr<Item>& p) { use(*p); }

class Queue {
  std::vector<std::shared_ptr<Item>> items_;
  std::shared_ptr<Item> last_;

 public:
  // the one path that keeps the parameter is dropped: it is owned, not read
  void move_when_all_flags_clear_ok(std::shared_ptr<Item> p, const Flags& c) {
    int acc = 0;
    if (c.f0 != 0)
      acc |= 1;
    if (c.f1 != 0)
      acc |= 2;
    if (c.f2 != 0)
      acc |= 4;
    if (c.f3 != 0)
      acc |= 8;
    if (c.f4 != 0)
      acc |= 16;
    if (c.f5 != 0)
      acc |= 32;
    if (c.f6 != 0)
      acc |= 64;
    if (acc != 0) {
      use(*p);
      return;
    }
    items_.push_back(std::move(p));
  }

  void move_when_flags_alternate_ok(std::shared_ptr<Item> p, const Flags& c) {
    int acc = 0;
    if (c.f0 != 0)
      acc |= 1;
    if (c.f1 != 0)
      acc |= 2;
    if (c.f2 != 0)
      acc |= 4;
    if (c.f3 != 0)
      acc |= 8;
    if (c.f4 != 0)
      acc |= 16;
    if (c.f5 != 0)
      acc |= 32;
    if (c.f6 != 0)
      acc |= 64;
    if (acc != 85) {
      use(*p);
      return;
    }
    items_.push_back(std::move(p));
  }

  // here the paths are dropped in the callee
  void move_when_callee_combines_flags_ok(std::shared_ptr<Item> p,
                                          const Flags& c) {
    if (combine_flags(c) != 85) {
      use(*p);
      return;
    }
    items_.push_back(std::move(p));
  }

  // the dropped path copies the parameter into a member: it is owned
  void copy_when_callee_combines_flags_ok(std::shared_ptr<Item> p,
                                          const Flags& c) {
    if (combine_flags(c) != 85) {
      use(*p);
      return;
    }
    last_ = p;
  }

  // the dropped path hands the parameter to a helper that only reads it, so
  // the copy at the call site is still unnecessary
  void readonly_with_feasible_observer_bad(std::shared_ptr<Item> p,
                                           const Flags& c) {
    if (combine_flags(c) != 85) {
      use(*p);
      return;
    }
    observe(p);
  }

  // the path that moves is one of those kept
  void move_when_all_flags_set_ok(std::shared_ptr<Item> p, const Flags& c) {
    int acc = 0;
    if (c.f0 != 0)
      acc |= 1;
    if (c.f1 != 0)
      acc |= 2;
    if (c.f2 != 0)
      acc |= 4;
    if (c.f3 != 0)
      acc |= 8;
    if (c.f4 != 0)
      acc |= 16;
    if (c.f5 != 0)
      acc |= 32;
    if (c.f6 != 0)
      acc |= 64;
    if (acc != 127) {
      use(*p);
      return;
    }
    items_.push_back(std::move(p));
  }

  // three flags: every path is kept
  void move_after_three_flags_ok(std::shared_ptr<Item> p, const Flags& c) {
    int acc = 0;
    if (c.f0 != 0)
      acc |= 1;
    if (c.f1 != 0)
      acc |= 2;
    if (c.f2 != 0)
      acc |= 4;
    if (acc != 5) {
      use(*p);
      return;
    }
    items_.push_back(std::move(p));
  }

  // the dropped path only reads the parameter
  void read_when_flags_alternate_bad(std::shared_ptr<Item> p, const Flags& c) {
    int acc = 0;
    if (c.f0 != 0)
      acc |= 1;
    if (c.f1 != 0)
      acc |= 2;
    if (c.f2 != 0)
      acc |= 4;
    if (c.f3 != 0)
      acc |= 8;
    if (c.f4 != 0)
      acc |= 16;
    if (c.f5 != 0)
      acc |= 32;
    if (c.f6 != 0)
      acc |= 64;
    if (acc != 85) {
      use(*p);
      return;
    }
    use(*p);
  }

  // the dropped path goes through every observer of the shared pointer
  void observe_when_flags_alternate_bad(std::shared_ptr<Item> p,
                                        const Flags& c) {
    int acc = 0;
    if (c.f0 != 0)
      acc |= 1;
    if (c.f1 != 0)
      acc |= 2;
    if (c.f2 != 0)
      acc |= 4;
    if (c.f3 != 0)
      acc |= 8;
    if (c.f4 != 0)
      acc |= 16;
    if (c.f5 != 0)
      acc |= 32;
    if (c.f6 != 0)
      acc |= 64;
    if (acc != 85) {
      use(*p);
      return;
    }
    if (p) {
      consume(p->x);
      use(*p.get());
    }
  }

  // the branch that moves can never run, and the only paths dropped are in the
  // callee on the other branch, which cannot lead to it
  void readonly_with_unrelated_drops_bad(std::shared_ptr<Item> p,
                                         int mode,
                                         const Flags& c) {
    if (mode == 0) {
      if (mode != 0) {
        items_.push_back(std::move(p));
        return;
      }
      use(*p);
      return;
    }
    use(*p);
    consume(combine_flags(c));
  }

  // the same branch with no paths dropped anywhere
  void readonly_without_drops_bad(std::shared_ptr<Item> p, int mode) {
    if (mode == 0) {
      if (mode != 0) {
        items_.push_back(std::move(p));
        return;
      }
    }
    use(*p);
  }

  // The branch that moves can never run, but a path the analysis refuted and
  // one it dropped look the same once paths were dropped before the branch,
  // and the move is taken as evidence that the parameter is owned.
  void FN_move_in_refuted_branch_bad(std::shared_ptr<Item> p, const Flags& c) {
    int acc = 0;
    if (c.f0 != 0)
      acc |= 1;
    if (c.f1 != 0)
      acc |= 2;
    if (c.f2 != 0)
      acc |= 4;
    if (c.f3 != 0)
      acc |= 8;
    if (c.f4 != 0)
      acc |= 16;
    if (c.f5 != 0)
      acc |= 32;
    if (c.f6 != 0)
      acc |= 64;
    if (acc > 127) {
      items_.push_back(std::move(p));
      return;
    }
    use(*p);
  }
};

} // namespace dropped_paths
