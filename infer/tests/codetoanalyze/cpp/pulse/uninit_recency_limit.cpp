/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace recency_limit_eviction {

// Pulse keeps a bounded number of edges per address (--pulse-recency-limit,
// 32 by default). When a callee's summary contributes that many edges to an
// address, applying it keeps the callee's edges and drops the caller's, here
// the uninitialized state of y. 31 byte stores plus the word store make 32.

typedef unsigned long long Word;
struct Record {
  Word x, y, a, b, c, d, e, f;
};

void write_31_edges(Record* r) {
  unsigned char* b = reinterpret_cast<unsigned char*>(r);
  b[16] = 0;
  b[17] = 0;
  b[18] = 0;
  b[19] = 0;
  b[20] = 0;
  b[21] = 0;
  b[22] = 0;
  b[23] = 0;
  b[24] = 0;
  b[25] = 0;
  b[26] = 0;
  b[27] = 0;
  b[28] = 0;
  b[29] = 0;
  b[30] = 0;
  b[31] = 0;
  b[32] = 0;
  b[33] = 0;
  b[34] = 0;
  b[35] = 0;
  b[36] = 0;
  b[37] = 0;
  b[38] = 0;
  b[39] = 0;
  b[40] = 0;
  b[41] = 0;
  b[42] = 0;
  b[43] = 0;
  b[44] = 0;
  b[45] = 0;
  reinterpret_cast<Word*>(r)[0] = 1;
}

void write_32_edges(Record* r) {
  unsigned char* b = reinterpret_cast<unsigned char*>(r);
  b[16] = 0;
  b[17] = 0;
  b[18] = 0;
  b[19] = 0;
  b[20] = 0;
  b[21] = 0;
  b[22] = 0;
  b[23] = 0;
  b[24] = 0;
  b[25] = 0;
  b[26] = 0;
  b[27] = 0;
  b[28] = 0;
  b[29] = 0;
  b[30] = 0;
  b[31] = 0;
  b[32] = 0;
  b[33] = 0;
  b[34] = 0;
  b[35] = 0;
  b[36] = 0;
  b[37] = 0;
  b[38] = 0;
  b[39] = 0;
  b[40] = 0;
  b[41] = 0;
  b[42] = 0;
  b[43] = 0;
  b[44] = 0;
  b[45] = 0;
  b[46] = 0;
  reinterpret_cast<Word*>(r)[0] = 1;
}

// Reported with --pulse-recency-limit 128.
Word FN_callee_edges_at_limit_keep_y_bad() {
  Record r;
  write_32_edges(&r);
  return r.y;
}

// One edge fewer: the caller's state survives and the read is reported.
Word callee_edges_below_limit_keep_y_bad() {
  Record r;
  write_31_edges(&r);
  return r.y;
}

Word callee_edges_at_limit_written_y_ok() {
  Record r;
  r.y = 7;
  write_32_edges(&r);
  return r.y;
}

} // namespace recency_limit_eviction
