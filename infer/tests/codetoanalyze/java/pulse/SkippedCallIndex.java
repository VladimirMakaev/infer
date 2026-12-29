/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

// an array element given by the result of a skipped call in a callee
public class SkippedCallIndex {

  static class Cell {
    Object data;
  }

  interface Slots {
    int slot(); // unknown: a skipped call
  }

  static int readSlot(Slots slots, Cell[] cells) {
    return cells[slots.slot()].data.hashCode();
  }

  // the callee reads the element that the caller knows to be cells[1]
  static int skippedIndexReadBad(Slots slots, Cell[] cells) {
    if (slots.slot() != 1) {
      return 0;
    }
    cells[1].data = null;
    return readSlot(slots, cells);
  }

  // another element
  static int skippedIndexOtherElementOk(Slots slots, Cell[] cells) {
    if (slots.slot() != 0) {
      return 0;
    }
    cells[1].data = null;
    if (cells[0].data == null) {
      return 0;
    }
    return readSlot(slots, cells);
  }
}
