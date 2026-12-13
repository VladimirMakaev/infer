/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Live inputs the limit skips before they run: at the call, the inputs with [x == 1] give 13
// stopped results each and fill the limit, and the live inputs ([x == 2]) are skipped. One of them
// is run beyond the limit, so a live path crosses the call (shapes from the stopped-branch
// diagnosis).

#include <string>

namespace stopped_branch {

struct Res {
  int v;
};

void use_str(const std::string& s); // unknown

// thirteen stopped paths when [x == 1], a normal return otherwise
void fail_many_when_one_bad(int x, int k) {
  if (x == 1) {
    Res* none = nullptr;
    if (k == 0) {
      none->v = 0;
    }
    if (k == 1) {
      none->v = 1;
    }
    if (k == 2) {
      none->v = 2;
    }
    if (k == 3) {
      none->v = 3;
    }
    if (k == 4) {
      none->v = 4;
    }
    if (k == 5) {
      none->v = 5;
    }
    if (k == 6) {
      none->v = 6;
    }
    if (k == 7) {
      none->v = 7;
    }
    if (k == 8) {
      none->v = 8;
    }
    if (k == 9) {
      none->v = 9;
    }
    if (k == 10) {
      none->v = 10;
    }
    if (k == 11) {
      none->v = 11;
    }
    none->v = 12;
  }
}

// variant A: the live path is the else of [a == 0]
struct StarvedA {
  void set_ok(std::string tok, int a, int b, int k, bool c) {
    tok_ = tok;
    if (c) {
      int x = 2;
      if (a == 0) {
        x = 1;
      }
      if (b == 0) {
        k = k + 1;
      }
      fail_many_when_one_bad(x, k);
      use_str(tok);
    }
  }
  std::string tok_;
};

// variant B: the live path is the then of [a == 0]
struct StarvedB {
  void set_ok(std::string tok, int a, int b, int k, bool c) {
    tok_ = tok;
    if (c) {
      int x = 1;
      if (a == 0) {
        x = 2;
      }
      if (b == 0) {
        k = k + 1;
      }
      fail_many_when_one_bad(x, k);
      use_str(tok);
    }
  }
  std::string tok_;
};

} // namespace stopped_branch
