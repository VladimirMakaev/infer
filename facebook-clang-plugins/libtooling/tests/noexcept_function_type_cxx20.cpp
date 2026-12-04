/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
template <class Sig>
struct Fn;

template <class R>
struct Fn<R()> {
  int plain;
};

template <class R>
struct Fn<R() noexcept> {
  int nothrow;
};

Fn<void()> plain;
Fn<void() noexcept> nothrow;
