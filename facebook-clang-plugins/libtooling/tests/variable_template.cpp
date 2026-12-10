/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

enum class Small { A, B };
enum class Large { A, B, C };

// each instantiation carries the hash of its own mangled name
template <typename E>
constexpr int last_v = static_cast<int>(E::B);

int read_both() { return last_v<Small> + last_v<Large>; }

// a partial specialization is still a template, so it carries no hash; its instantiation does
template <typename E>
constexpr int last_v<E*> = 1;

int read_pointer() { return last_v<Small*>; }
