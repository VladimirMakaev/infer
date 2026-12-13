/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <string>

// A copy into an intermediate or a field made on a rescued path (kept beyond the disjunct limit) is
// reported once its source is no longer used on that path. Below, the source is used after the copy
// on the rescued path only, and that path goes at the join before the use: another path ending the
// source must not count.

namespace disjunct_rescue_source_end {

void use_const(const std::string& s);
void consume(std::string s);
std::string make_str();

// stops when tag is k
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
#define STEPS20 STEPS4(3) STEPS4(7) STEPS4(11) STEPS4(15) STEPS4(19)

// an ordinary path also copies the source, then reaches the end of its scope
void intermediate_source_ended_on_ordinary_path_ok(bool b, int tag) {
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

struct Holder {
  std::string field_;
  void field_source_ended_on_ordinary_path_ok(bool b, int tag);
};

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
void intermediate_source_used_later_then_rescue_exits_ok(bool b, int tag) {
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
void intermediate_source_ended_on_sibling_rescued_path_ok(bool a, bool b, int tag) {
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

} // namespace disjunct_rescue_source_end
