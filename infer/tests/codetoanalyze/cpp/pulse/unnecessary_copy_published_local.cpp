/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <string>

// A local whose address a global holds can be changed by any call Pulse does not see into, without
// that showing in the state: a copy of it taken before such a call is a snapshot, not a copy that
// a reference could replace.
namespace copy_published_local {

void opaque(); // no body
void use(int x); // no body
void calls_opaque() { opaque(); }

std::string* published = nullptr;
std::string global_name;

void change_published() {
  if (published) {
    (*published)[0] = 'X';
  }
}

// the allocator runs user code that the model of the string constructor does not describe
template <class T>
struct CallbackAllocator : std::allocator<T> {
  using value_type = T;
  template <class U>
  struct rebind {
    using other = CallbackAllocator<U>;
  };
  CallbackAllocator() = default;
  template <class U>
  CallbackAllocator(const CallbackAllocator<U>&) {}
  T* allocate(std::size_t n) {
    change_published();
    return std::allocator<T>{}.allocate(n);
  }
};
using CallbackString =
    std::basic_string<char, std::char_traits<char>, CallbackAllocator<char>>;

#define LONG_TEXT \
  "a string long enough to require an allocation rather than small string storage"

void published_then_opaque_call_ok() {
  std::string text(LONG_TEXT);
  std::string snapshot(text);
  published = &text;
  opaque();
  published = nullptr;
  if (text != snapshot) {
    use(1);
  }
}

void published_then_custom_allocator_ok() {
  std::string text(LONG_TEXT);
  std::string snapshot(text);
  published = &text;
  CallbackString other(LONG_TEXT);
  published = nullptr;
  if (text != snapshot) {
    use(1);
  }
}

void published_then_callee_with_opaque_call_ok() {
  std::string text(LONG_TEXT);
  std::string snapshot(text);
  published = &text;
  calls_opaque();
  published = nullptr;
  if (text != snapshot) {
    use(1);
  }
}

void published_before_copy_ok() {
  std::string text(LONG_TEXT);
  published = &text;
  std::string snapshot(text);
  opaque();
  published = nullptr;
  if (text != snapshot) {
    use(1);
  }
}

void copy_published_then_opaque_call_ok() {
  std::string text(LONG_TEXT);
  std::string snapshot(text);
  published = &snapshot;
  opaque();
  published = nullptr;
  if (text != snapshot) {
    use(1);
  }
}

// control: a callee with a body that changes the published local was already understood
void published_then_visible_change_ok() {
  std::string text(LONG_TEXT);
  std::string snapshot(text);
  published = &text;
  change_published();
  published = nullptr;
  if (text != snapshot) {
    use(1);
  }
}

// controls: no opaque call while a global reaches the local, so nothing can change it
void opaque_call_then_published_bad() {
  std::string text(LONG_TEXT);
  std::string snapshot(text);
  opaque();
  published = &text;
  published = nullptr;
  if (text != snapshot) {
    use(1);
  }
}

void unpublished_before_opaque_call_bad() {
  std::string text(LONG_TEXT);
  std::string snapshot(text);
  published = &text;
  published = nullptr;
  opaque();
  if (text != snapshot) {
    use(1);
  }
}

void never_published_bad() {
  std::string text(LONG_TEXT);
  std::string snapshot(text);
  opaque();
  if (text != snapshot) {
    use(1);
  }
}

// control: a copy of a global stays reported, as before
void global_source_then_opaque_call_bad() {
  std::string snapshot(global_name);
  opaque();
  use(static_cast<int>(snapshot.size()));
}

} // namespace copy_published_local
