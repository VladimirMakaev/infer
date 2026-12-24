/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <array>

namespace array_route_selection {

struct Slot {
  bool owner;
  int value;
};

struct Route {
  Slot* rx;
  bool remote;
  bool attached;
};

void retire(Route& route) { route.rx = nullptr; }

struct Selector {
  std::array<Slot, 4> slots;
  std::array<Route, 4> routes;
  std::array<unsigned, 4> order;
  unsigned count;

  int FP_select_ok();
  int cached_end_select_ok();
};

// FP: repeated end() calls on the array are not known to return the same value
int Selector::FP_select_ok() {
  auto unused = std::find_if(
      slots.begin(), slots.end(), [](const Slot& slot) { return !slot.owner; });
  Route* paused = nullptr;
  if (unused == slots.end()) {
    for (auto& route : routes) {
      if (route.rx && !route.attached) {
        paused = &route;
        break;
      }
    }
  }
  Route* oldest = nullptr;
  for (unsigned i = 0; i < count && i < order.size(); ++i) {
    const auto idx = order[i];
    if (idx >= routes.size()) {
      continue;
    }
    auto& route = routes[idx];
    if (route.remote && route.attached &&
        (route.rx || unused != slots.end() || paused)) {
      oldest = &route;
      break;
    }
  }
  if (!oldest) {
    return 0;
  }
  auto* slot = oldest->rx;
  if (!slot) {
    if (unused != slots.end()) {
      slot = &*unused;
    } else {
      // no unused slot and no slot on the route, so `paused` was set above
      slot = paused->rx;
      retire(*paused);
    }
  }
  return slot->value;
}

// The same selection comparing against one cached end().
int Selector::cached_end_select_ok() {
  const auto end = slots.end();
  auto unused = std::find_if(
      slots.begin(), end, [](const Slot& slot) { return !slot.owner; });
  Route* paused = nullptr;
  if (unused == end) {
    for (auto& route : routes) {
      if (route.rx && !route.attached) {
        paused = &route;
        break;
      }
    }
  }
  Route* oldest = nullptr;
  for (unsigned i = 0; i < count && i < order.size(); ++i) {
    const auto idx = order[i];
    if (idx >= routes.size()) {
      continue;
    }
    auto& route = routes[idx];
    if (route.remote && route.attached &&
        (route.rx || unused != end || paused)) {
      oldest = &route;
      break;
    }
  }
  if (!oldest) {
    return 0;
  }
  auto* slot = oldest->rx;
  if (!slot) {
    if (unused != end) {
      slot = &*unused;
    } else {
      slot = paused->rx;
      retire(*paused);
    }
  }
  return slot->value;
}

int null_route_bad() {
  Route* route = nullptr;
  return route->rx != nullptr;
}

} // namespace array_route_selection
