/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// This header is not translated, see --skip-translation-headers in the
// Makefile.
namespace untranslated {

// libstdc++ declares the C++20 memory orders with the enumeration's name,
// libc++ with [auto]
enum class order : int { relaxed, consume, acquire, release, acq_rel, seq_cst };
inline constexpr order order_seq_cst = order::seq_cst;

enum class kind : unsigned { first = 7, second = 9 };
inline constexpr kind kind_second = kind::second;

// not the standard constant: its value is the one of its own initializer
inline constexpr kind memory_order_relaxed = kind::first;

struct holder {
  static constexpr kind member = kind::first;
};

template <typename T>
struct template_holder {
  static constexpr kind member = kind::second;
};

enum unscoped { unscoped_a = 3, unscoped_b = 5 };
inline constexpr unscoped unscoped_b_constant = unscoped_b;

// constant, but not [constexpr]
const kind const_kind = kind::second;

// [constexpr], but not of an enumeration type
inline constexpr int* no_pointer = nullptr;

enum class small : unsigned char { zero = 0, one = 1 };
// converted to the underlying type, this is [small::one]
inline constexpr small narrowed = static_cast<small>(257);

enum class large : unsigned { zero = 0, float_one = 0x3f800000u };
// the bits of [1.0f], this is [large::float_one]
inline constexpr large float_bits = __builtin_bit_cast(large, 1.0f);

kind compute_kind();
// only known at run time
inline const kind computed_kind = compute_kind();

} // namespace untranslated
