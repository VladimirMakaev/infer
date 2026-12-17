/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#ifndef CAPTURE_FLAG
#error The unblocked forwarded definition must be preserved.
#endif

#ifdef LOST_OPERAND
#error The argument of a blocked flag must be removed with it.
#endif

#if defined(NEXT_FLAG_REQUIRED) && !defined(NEXT_FLAG)
#error The option after a blocked flag without an argument must be preserved.
#endif

int capture_ok(void) { return 7; }
