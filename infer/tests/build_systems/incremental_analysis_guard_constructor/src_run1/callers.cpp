/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "guards.h"

void forward_action_bad(Owner& owner) { ForwardAction action(owner); }

void reverse_action_ok(Owner& owner) { ReverseAction action(owner); }
