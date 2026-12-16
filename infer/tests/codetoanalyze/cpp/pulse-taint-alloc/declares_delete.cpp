/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A function named like Infer's builtin __delete: see synthetic_delete_ok in
// builtins.cpp.
extern "C" void __delete(void* p);

void call_declared_delete() { __delete(nullptr); }
