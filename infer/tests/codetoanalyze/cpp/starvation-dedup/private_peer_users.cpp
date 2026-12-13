/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// See private_peer.h. open_bad() and ba_bad() take gate_a and gate_b in
// reverse orders, and only one of them reports it. Gate::ab() would report the
// side of open_bad() in private_peer.cpp, but the other side there is a private
// helper, which is never compared, so the inversion is reported here.

#include "private_peer.h"

void Gate::ba_bad() { ba_locked(); }

void open_bad(Gate* gate) { gate->ab(); }
