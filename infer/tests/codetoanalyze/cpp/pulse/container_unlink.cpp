/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <forward_list>
#include <list>

// Unlink paths that need no model, pinned silent: unlike pop_front/pop_back,
// they never write a successor through a node's own back link.

bool is_odd(int x) { return x % 2 != 0; }

int list_ref_across_remove_ok(std::list<int>& l) {
  if (l.empty()) {
    return 0;
  }
  int& r = l.front();
  l.remove(999);
  return r;
}

int list_ref_across_remove_if_ok(std::list<int>& l) {
  if (l.empty()) {
    return 0;
  }
  int& r = l.front();
  l.remove_if(is_odd);
  return r;
}

int list_ref_across_unique_ok(std::list<int>& l) {
  if (l.empty()) {
    return 0;
  }
  int& r = l.front();
  l.unique();
  return r;
}

int list_ref_across_resize_ok(std::list<int>& l) {
  if (l.empty()) {
    return 0;
  }
  int& r = l.front();
  l.resize(4);
  return r;
}

void list_remove_twice_ok(std::list<int>& l) {
  l.remove(1);
  l.remove(2);
}

void list_unique_then_remove_ok(std::list<int>& l) {
  l.unique();
  l.remove(1);
}

void list_resize_twice_ok(std::list<int>& l) {
  l.resize(4);
  l.resize(2);
}

// forward_list is not modelled yet; these pin whatever model it gets.
int flist_ref_across_remove_ok(std::forward_list<int>& f) {
  if (f.empty()) {
    return 0;
  }
  int& r = f.front();
  f.remove(999);
  return r;
}

void flist_pop_twice_ok(std::forward_list<int>& f) {
  if (!f.empty()) {
    f.pop_front();
  }
  if (!f.empty()) {
    f.pop_front();
  }
}

void flist_erase_after_twice_ok(std::forward_list<int>& f) {
  auto it = f.before_begin();
  f.erase_after(it);
  f.erase_after(it);
}

void flist_remove_twice_ok(std::forward_list<int>& f) {
  f.remove(1);
  f.remove(2);
}

// The modelled paths, for contrast: erase and clear relink or empty the container and are already
// covered, and popping twice is the shape that needed the model in the first place.
void list_erase_twice_ok(std::list<int>& l) {
  if (l.size() >= 2) {
    auto it = l.begin();
    it = l.erase(it);
    l.erase(it);
  }
}

void list_clear_then_pop_ok(std::list<int>& l) {
  l.clear();
  if (!l.empty()) {
    l.pop_front();
  }
}
