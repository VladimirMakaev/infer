/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <map>
#include <string>
#include <utility>

// A copy assigned into a field is reached by paths of different lengths. The copy keeps the
// timestamp of one path only, while the copy assignment that made it is seen at the timestamp of
// each path: the copy assignment on the longer path is part of the copy, not a use of its source.
// Whether the source is read after the copy is decided path by path, also through aliases.

namespace unnecessary_copy_field_paths {

void step(int x); // no body
void remember(std::map<int, std::string>* map); // no body
void remember_const(const std::map<int, std::string>& map); // no body
std::size_t remembered_size(); // no body

const std::map<int, std::string>* kept;
void keep(const std::map<int, std::string>* map) { kept = map; }
std::size_t kept_size() { return kept->size(); }

struct Payload {
  std::map<int, std::string> map;
  int tag;
};

struct Watcher {
  explicit Watcher(const std::map<int, std::string>* map); // no body
  std::size_t size() const; // no body
};

struct Holder {
  std::map<int, std::string> table_;
  std::map<int, std::string> other_;
  Payload payload_;

  void copy_into_field_after_longer_else_bad(bool b) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    if (b) {
      step(1);
    } else {
      step(1);
      step(2);
      step(3);
      step(4);
    }
    table_ = fresh;
  }

  void copy_into_field_after_longer_then_bad(bool b) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    if (b) {
      step(1);
      step(2);
      step(3);
    }
    table_ = fresh;
  }

  // the source is read after the copy
  int copy_into_field_source_read_after_ok(bool b) {
    std::map<int, std::string> fresh;
    if (b) {
      step(1);
    } else {
      step(1);
      step(2);
      step(3);
    }
    table_ = fresh;
    return static_cast<int>(fresh.size());
  }

  // the copy into table_ is needed, as the source is copied again afterwards; only the copy into
  // other_ is unnecessary
  void copy_into_field_then_copied_again_bad(bool b) {
    std::map<int, std::string> fresh;
    if (b) {
      step(1);
    } else {
      step(1);
      step(2);
      step(3);
    }
    table_ = fresh;
    other_ = fresh;
  }

#define STEPS_4 \
  step(1);      \
  step(2);      \
  step(3);      \
  step(4)
#define STEPS_8 \
  STEPS_4;      \
  STEPS_4
#define STEPS_24 \
  STEPS_8;       \
  STEPS_8;       \
  STEPS_8

  // the source is read after the copy on the shortest of three paths: the copy made on a longer
  // path is later than that read, but the read is still after the copy on its own path
  std::size_t copy_into_field_then_read_on_short_middle_path_ok(int k) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    if (k == 0) {
      STEPS_8;
    } else if (k == 1) {
      step(1);
    } else {
      STEPS_24;
    }
    table_ = fresh;
    if (k == 1) {
      return fresh.size();
    }
    return 0;
  }

  std::size_t copy_into_field_then_read_on_short_last_path_ok(int k) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    if (k == 0) {
      STEPS_24;
    } else if (k == 1) {
      STEPS_8;
    } else {
      step(1);
    }
    table_ = fresh;
    if (k != 0 && k != 1) {
      return fresh.size();
    }
    return 0;
  }

  // the source is read after the copy through a reference or a pointer to it
  std::size_t copy_into_field_then_read_through_ref_alias_ok(bool b) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    const auto& alias = fresh;
    if (b) {
      step(1);
    } else {
      STEPS_4;
    }
    table_ = fresh;
    return alias.size();
  }

  std::size_t copy_into_field_then_read_through_ptr_alias_ok(bool b) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    const auto* alias = &fresh;
    if (b) {
      step(1);
    } else {
      STEPS_4;
    }
    table_ = fresh;
    return alias->size();
  }

  // the read after the copy is on an earlier line
  std::size_t copy_into_field_then_read_at_earlier_line_ok(bool b) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    goto copy;
  read:
    return fresh.size();
  copy:
    if (b) {
      step(1);
    } else {
      STEPS_4;
    }
    table_ = fresh;
    goto read;
  }

  // the source is moved from after the copy: moving it into table_ instead would empty other_
  void copy_into_field_then_source_moved_ok(bool b) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    if (b) {
      step(1);
    } else {
      STEPS_4;
    }
    table_ = fresh;
    other_ = std::move(fresh);
  }

  struct View {
    const std::map<int, std::string>* map;
  };
  static std::size_t view_size(const View& view);

  // the source is read after the copy through an object holding its address
  std::size_t copy_into_field_then_read_through_view_ok(bool b) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    View view{&fresh};
    if (b) {
      step(1);
    } else {
      STEPS_4;
    }
    table_ = fresh;
    return view_size(view);
  }

  // the source's address is handed to code without a body before the copy, and that code may read
  // the source afterwards through it
  std::size_t copy_into_field_after_escape_to_unknown_code_ok(bool b) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    remember(&fresh);
    if (b) {
      step(1);
    } else {
      STEPS_4;
    }
    table_ = fresh;
    return remembered_size();
  }

  std::size_t copy_into_field_after_const_escape_to_unknown_code_ok(bool b) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    remember_const(fresh);
    if (b) {
      step(1);
    } else {
      STEPS_4;
    }
    table_ = fresh;
    return remembered_size();
  }

  std::size_t copy_into_field_after_escape_to_constructor_ok(bool b) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    Watcher watcher(&fresh);
    if (b) {
      step(1);
    } else {
      STEPS_4;
    }
    table_ = fresh;
    return watcher.size();
  }

  std::size_t copy_into_field_after_escape_to_global_ok(bool b) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    keep(&fresh);
    if (b) {
      step(1);
    } else {
      STEPS_4;
    }
    table_ = fresh;
    return kept_size();
  }

  // a reference to a part of the source, made before the copy, reads that part afterwards
  std::size_t copy_into_field_then_read_through_part_alias_ok(bool b) {
    Payload fresh;
    fresh.map[1] = "a";
    fresh.tag = 7;
    std::map<int, std::string>& part = fresh.map;
    if (b) {
      step(1);
    } else {
      STEPS_4;
    }
    payload_ = fresh;
    return part.size();
  }

  // only the address of the source is used after the copy, which moving from it does not change
  bool copy_into_field_then_address_compared_bad() {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    table_ = fresh;
    std::map<int, std::string>* address = &fresh;
    return address != nullptr;
  }

  // only a scalar member of the source is read after the copy: the implicit move assignment copies
  // it, so moving from the source does not change it
  int copy_into_field_then_scalar_member_read_bad() {
    Payload fresh;
    fresh.map[1] = "a";
    fresh.tag = 7;
    payload_ = fresh;
    return fresh.tag;
  }
};

struct Token {
  int kind;
  std::string value;
};

std::string scan(int x); // no body
void push(const Token& token); // no body

// the assignments of the source's own class, even without a summary, keep nothing of it
void copy_into_field_of_local_after_assignment_bad(bool b) {
  std::string scalar;
  scalar = scan(1);
  if (b) {
    step(1);
  } else {
    STEPS_4;
  }
  Token token{1, {}};
  token.value = scalar;
  push(token);
}

int consume(std::map<int, std::string> map); // no body

// pass-by-value copies are unnecessary here: the read on the longer path happens before the copy on
// that path (on the same line), and the read in the other branch is on a path that makes no copy
// clang-format off
int copy_into_intermediate_after_read_on_its_path_bad(bool b) {
  std::map<int, std::string> fresh;
  fresh[1] = "a";
  int n = 0;
  if (b) { step(1); } else { step(2); step(3); step(4); n = fresh.size(); } return n + consume(fresh);
}
// clang-format on

int copy_into_intermediate_read_on_disjoint_branch_bad(int k) {
  std::map<int, std::string> fresh;
  fresh[1] = "a";
  if (k != 2) {
    if (k == 0) {
      step(1);
    } else {
      STEPS_8;
      STEPS_4;
    }
    return consume(fresh);
  }
  STEPS_4;
  step(5);
  step(6);
  return static_cast<int>(fresh.size());
}

// one expansion makes two copies of the source into the same field of different objects, at one
// location: moving the source into the first would empty what the second copies
// clang-format off
#define COPY_INTO_BOTH(a, b, src, cond) (a).table_ = src; if (cond) (b).table_ = src
// clang-format on

void copy_into_fields_of_two_objects_in_one_expansion_ok(Holder& a,
                                                         Holder& b,
                                                         bool cond) {
  std::map<int, std::string> fresh;
  fresh[1] = "a";
  COPY_INTO_BOTH(a, b, fresh, cond);
}

} // namespace unnecessary_copy_field_paths
