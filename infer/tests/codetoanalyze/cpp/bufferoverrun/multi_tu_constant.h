/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Constants defined in a header: every translation unit that includes it has its own definition
// and its own initializer. Both multi_tu_constant_use.cpp and multi_tu_constant_other.cpp use them.

template <bool B>
struct MultiTuBool {
  static constexpr bool value = B;
};

struct MultiTuSizes {
  static const int kLength = 4;
};

constexpr int kMultiTuLength = 4;

const int kMultiTuConstLength = 4;

#include <string.h>

template <class T, T v>
struct MultiTuIntegralConstant {
  static constexpr T value = v;
};

template <class A, class B>
struct MultiTuIsSame : MultiTuIntegralConstant<bool, false> {};

template <class A>
struct MultiTuIsSame<A, A> : MultiTuIntegralConstant<bool, true> {};

// A string whose copy takes a fast path when a library constant says so, as a standard library's
// string does. The element-wise path is dead for char.
struct MultiTuString {
  char data[8];

  MultiTuString(const char* s) { copy(data, s, strlen(s) + 1); }

  static void copy(char* dst, const char* src, unsigned long n) {
    if (MultiTuIsSame<char, char>::value) {
      memcpy(dst, src, n);
      return;
    }
    for (unsigned long i = 0; i < n + 8; i++) {
      dst[i] = src[i];
    }
  }
};

// a string parameter with a literal default argument, in a class of the header
struct MultiTuEventLog {
  char emit(const char* type, const MultiTuString& fields = "") { return fields.data[0]; }
};
