/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "guards.h"

#if ACTION_ACTIVE
ForwardAction::ForwardAction(Owner& owner) { owner.value++; }
ReverseAction::ReverseAction(Owner& owner) { owner.value++; }
#else
ForwardAction::ForwardAction(Owner&) {}
ReverseAction::ReverseAction(Owner&) {;}
#endif
