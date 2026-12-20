/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <array>
#include <optional>
#include <utility>
#include <vector>

namespace ranges_validated_search {

struct Row {
  int payload;
  std::optional<int> parent;
};

struct File {
  std::vector<Row> rows;

  const Row* root() const {
    auto p = std::ranges::find_if(
        rows, [](const Row& r) { return !r.parent.has_value(); });
    return p == rows.end() ? nullptr : &*p;
  }
};

std::optional<File> validated(File f) {
  if (f.root() == nullptr) {
    return std::nullopt;
  }
  return std::move(f);
}

namespace {

// FP: same invariant loss; the report lands in the callee, not the caller
int FP_through_callee_ok(const File& f) { return f.root()->payload; }

} // namespace

// FP: a validated result does not carry the repeated search's invariant
int FP_checked_direct_ok(const File& f) {
  auto r = validated(f);
  if (!r) {
    return 0;
  }
  return r->root()->payload;
}

int checked_forwarded_ok(const File& f) {
  auto r = validated(f);
  if (!r) {
    return 0;
  }
  return FP_through_callee_ok(*r);
}

int unchecked_bad() {
  File f{};
  return f.root()->payload;
}

struct Tile {
  char tag;
  int value;
};

constexpr std::array<Tile, 3> tiles{{{'a', 1}, {'b', 2}, {'?', 0}}};

const Tile* by_tag(char c) {
  auto p = std::ranges::find(tiles, c, &Tile::tag);
  return p == tiles.end() ? nullptr : &*p;
}

// FP: membership of a tag in a constant table is not modelled
int FP_fallback_tag_ok() { return by_tag('?')->value; }

int unknown_tag_bad(char c) { return by_tag(c)->value; }

} // namespace ranges_validated_search
