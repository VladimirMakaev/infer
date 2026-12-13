/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <string>

// With tag 1 only the return of [return_after_20_stops] applies, and it is kept beyond the
// disjunct limit (rescued) in the caller. A rescued path goes, unrecorded, at a join with a live
// ordinary path: what it did before cannot make a report whose evidence would come after.

namespace disjunct_rescue_join {

void use_const(const std::string& s);
void consume(std::string s);
std::string make_str();

int step(int tag, int k) {
  if (tag == k) {
    abort();
  }
  return k;
}

#define STEPS4(k)   \
  step(tag, k);     \
  step(tag, k + 1); \
  step(tag, k + 2); \
  step(tag, k + 3);

int return_after_20_stops(int tag) {
  STEPS4(3) STEPS4(7) STEPS4(11) STEPS4(15) STEPS4(19) return 10;
}

// the copy is made on the rescued path and modified after the join
void ternary_copy_modified_ok(bool b, const std::string& src) {
  std::string s = b ? (return_after_20_stops(1), std::string(src)) : std::string("lit");
  s += "x";
  use_const(s);
}

// The same copy is never modified, but the rescued path goes at the join before the end of the
// copy's scope, so it is not reported (as without the rescue).
void FN_ternary_copy_unmodified_bad(bool b, const std::string& src) {
  std::string s = b ? (return_after_20_stops(1), std::string(src)) : std::string("lit");
  use_const(s);
}

// control: no helper
void ternary_copy_modified_no_helper_ok(bool b, const std::string& src) {
  std::string s = b ? std::string(src) : std::string("lit");
  s += "x";
  use_const(s);
}

// a copy made on the rescued path that reaches the end of its scope is reported
void copy_on_rescued_path_bad(const std::string& src) {
  return_after_20_stops(1);
  std::string c = src;
  use_const(c);
}

struct Holder {
  std::string field_;
  void field_copy_source_used_later_ok(bool b, std::string src);
  void field_copy_no_helper_bad(std::string src);
  void field_source_ended_on_ordinary_path_ok(bool b, int tag);
};

// the source is used again on the rescued path only
void Holder::field_copy_source_used_later_ok(bool b, std::string src) {
  if (b) {
    return_after_20_stops(1);
    field_ = src;
  }
  if (b) {
    use_const(src);
  }
}

// control: no helper, the source is never used again
void Holder::field_copy_no_helper_bad(std::string src) { field_ = src; }

// the source of the intermediate copy is used again on the rescued path only
void intermediate_source_used_later_ok(bool b) {
  std::string src = "abc";
  if (b) {
    return_after_20_stops(1);
    consume(src);
  }
  if (b) {
    use_const(src);
  }
}

// control: no helper, the source is never used again
void intermediate_no_helper_bad() {
  std::string src = "abc";
  consume(src);
}

// the parameter is read, then written, on the rescued path only
void param_used_on_rescued_path_ok(std::string p, bool b) {
  if (b) {
    return_after_20_stops(1);
    use_const(p);
  }
  if (b) {
    p += "x";
  }
}

// control: read on every path, never written
void param_read_bad(std::string p, bool b) {
  if (b) {
    return_after_20_stops(1);
  }
  use_const(p);
}

// 20 calls that stop when tag is 3..22: on the path that continues, this procedure's own stops fill
// the disjunct limit, and the continuing path is kept beyond it (rescued)
#define STEPS20 STEPS4(3) STEPS4(7) STEPS4(11) STEPS4(15) STEPS4(19)

// A copy into an intermediate or a field made on a rescued path is reported once its source is no
// longer used on that path. Below, the source is used after the copy on the rescued path only, and
// that path goes at the join before the use: another path ending the source must not count.

// an ordinary path also copies the source, then reaches the end of its scope
void intermediate_source_ended_on_ordinary_path_ok(bool b) {
  std::string src = make_str();
  if (!b) {
    consume(src);
    use_const(src);
  } else {
    return_after_20_stops(1);
    consume(src);
  }
  if (b) {
    use_const(src);
  }
}

// the same with this procedure's own stops
void intermediate_source_ended_on_ordinary_path_own_stops_ok(bool b, int tag) {
  std::string src = make_str();
  if (!b) {
    consume(src);
    use_const(src);
  } else {
    STEPS20 consume(src);
  }
  if (b) {
    use_const(src);
  }
}

// the same for a copy into a field
void Holder::field_source_ended_on_ordinary_path_ok(bool b, int tag) {
  std::string src = make_str();
  if (!b) {
    field_ = src;
    use_const(src);
  } else {
    STEPS20 field_ = src;
  }
  if (b) {
    use_const(src);
  }
}

// a later rescued path, which did not make the copy, reaches the exit
void intermediate_source_used_later_then_rescue_exits_ok(bool b) {
  std::string src = make_str();
  if (b) {
    return_after_20_stops(1);
    consume(src);
  }
  if (b) {
    use_const(src);
  }
  return_after_20_stops(1);
}

// the same with this procedure's own stops
void intermediate_source_used_later_then_rescue_exits_own_stops_ok(bool b, int tag) {
  std::string src = make_str();
  if (b) {
    STEPS20 consume(src);
  }
  if (b) {
    use_const(src);
  }
  STEPS20 return;
}

// the same, the later rescued path returning a value
int intermediate_source_used_later_then_rescue_returns_ok(bool b, int tag) {
  std::string src = make_str();
  if (b) {
    STEPS20 consume(src);
  }
  if (b) {
    use_const(src);
  }
  STEPS20 return 1;
}

// the rescued path splits: one branch returns, ending the source, the other uses the source after
// it goes at the join
void intermediate_source_ended_on_sibling_rescued_path_ok(bool a, bool b) {
  std::string src = make_str();
  if (a) {
    return_after_20_stops(1);
    consume(src);
    if (b) {
      return;
    }
  }
  use_const(src);
}

// the same with this procedure's own stops
void intermediate_source_ended_on_sibling_rescued_path_own_stops_ok(bool a, bool b, int tag) {
  std::string src = make_str();
  if (a) {
    STEPS20 consume(src);
    if (b) {
      return;
    }
  }
  use_const(src);
}

// control: the source is not used after the copy made on the rescued path
void intermediate_source_last_use_on_rescued_path_bad(int tag) {
  std::string src = make_str();
  STEPS20 consume(src);
}

} // namespace disjunct_rescue_join
