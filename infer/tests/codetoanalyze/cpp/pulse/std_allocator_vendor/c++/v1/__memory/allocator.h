/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A vendored header at the path of libc++'s allocator, with explicit specializations of the
// allocator: where the header is says nothing about what their constructors do. The suite skips the
// translation of this header, as a capture skips the library headers.

#pragma once

#include <memory>
#include <string>

namespace std_allocator_constructor {
struct VendorElement {};
struct VendorCounted {};
struct VendorPointer {};
struct VendorVariadic {};
struct VendorVolatile {};
extern std::string* vendor_watched_string;
} // namespace std_allocator_constructor

namespace std {
template <>
struct allocator<std_allocator_constructor::VendorElement> {
  using value_type = std_allocator_constructor::VendorElement;
  allocator() noexcept; // defined elsewhere
};

template <>
struct allocator<std_allocator_constructor::VendorCounted> {
  using value_type = std_allocator_constructor::VendorCounted;
  allocator() noexcept {
    std_allocator_constructor::vendor_watched_string->push_back('!');
  }
};

// not one of the standard forms: its body is not translated, and the call checks its argument
template <>
struct allocator<std_allocator_constructor::VendorPointer> {
  using value_type = std_allocator_constructor::VendorPointer;
  __attribute__((nonnull(2))) explicit allocator(int* source) noexcept {}
};

// not standard forms either: a variadic constructor, and one from a volatile reference
template <>
struct allocator<std_allocator_constructor::VendorVariadic> {
  using value_type = std_allocator_constructor::VendorVariadic;
  allocator(...) noexcept {}
};

template <>
struct allocator<std_allocator_constructor::VendorVolatile> {
  using value_type = std_allocator_constructor::VendorVolatile;
  allocator(const volatile allocator<int>&) noexcept {}
};
} // namespace std
