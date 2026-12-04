/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Each branch of a conditional expression stores the result in the return
// variable, then both branches flow through a join and the node of the return
// statement into the exit node. In Textual, return names the return variable,
// so the stores stay where they are and the procedure keeps this shape.

int select(int x) { return x > 0 ? 1 : 2; }
