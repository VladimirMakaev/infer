/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

namespace textual_field_types {

template <typename T>
struct PtrImpl {
  T* ptr_;
  T* ptr() const { return ptr_; }
};

// Adds no field to its base, as std::__uniq_ptr_data does to std::__uniq_ptr_impl: field_types.cpp
// names it only as the type of Holder::data_, whose fields it accesses as PtrImpl's.
template <typename T>
struct PtrData : PtrImpl<T> {};

template <typename T>
struct Holder {
  PtrData<T> data_;
  T* get() const { return data_.ptr(); }
};

} // namespace textual_field_types
