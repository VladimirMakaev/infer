/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A method whose path needs a member flag to be false also has a latent null dereference of a
// global, through a callee. Both values are 0 on that path, and Pulse represents them by one
// value. The dereference must stay latent in a caller that only makes the flag false: the caller
// says nothing about the global.

namespace latent_null_shared_zero {

int* g_sink; // installed at startup

// tolerates a missing sink
void flush() {
  if (g_sink != nullptr) {
    *g_sink = 0;
  }
}

// assumes the sink is installed
void write_sink(int v) { *g_sink = v; }

struct Lazy {
  bool ready_;
  int* target_;
  void init();
  void init_target();
};

void Lazy::init() {
  if (ready_) {
    return;
  }
  flush();
  write_sink(1);
  ready_ = true;
}

void reset_then_init_latent(Lazy* lazy) {
  lazy->ready_ = false;
  lazy->init();
}

// the same from a constructor, with the flag's default member initializer
struct ConstructedLatent {
  bool ready_{false};
  ConstructedLatent() { init(); }
  void init() {
    if (ready_) {
      return;
    }
    flush();
    write_sink(1);
    ready_ = true;
  }
};

void construct_ok() { ConstructedLatent constructed; }

void store(int* p) { *p = 1; }

void Lazy::init_target() {
  if (ready_) {
    return;
  }
  store(target_);
  ready_ = true;
}

void reset_then_init_null_target_bad(Lazy* lazy) {
  lazy->ready_ = false;
  lazy->target_ = nullptr;
  lazy->init_target();
}

void store_if_null(int* p) {
  if (p == nullptr) {
    store(p);
  }
}

void store_if_null_with_null_bad() { store_if_null(nullptr); }

// the caller makes both the global null and the flag false
void null_sink_and_reset_then_init_bad(Lazy* lazy) {
  g_sink = nullptr;
  lazy->ready_ = false;
  lazy->init();
}

// the latent caller is reported one caller up, which makes the global null
void null_sink_then_reset_then_init_bad(Lazy* lazy) {
  g_sink = nullptr;
  reset_then_init_latent(lazy);
}

} // namespace latent_null_shared_zero
