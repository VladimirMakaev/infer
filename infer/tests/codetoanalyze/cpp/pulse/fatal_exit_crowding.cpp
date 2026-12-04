/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A fatal exit that a helper can reach on many paths is kept once per path, and every copy used to
// take one of the disjuncts a capped call can keep. The paths that go on were dropped instead.

namespace fatal_exit_crowding {

[[noreturn]] void report_error(const char* message);
int next_kind();
int setting(int index);

struct Hier {
  int size;
};

Hier hier1{1};
Hier hier2{2};
Hier hier3{3};

// one exit site, reached by every caller of [log_message]
void check_setting(int index) {
  if (setting(index) < 0) {
    report_error("bad setting");
  }
}

void log_message() {
  check_setting(1);
  check_setting(2);
  check_setting(3);
}

// 4 paths that go on, the last one returning null, and 12 exits at the same site
Hier* load() {
  int kind = next_kind();
  if (kind == 1) {
    log_message();
    return &hier1;
  }
  if (kind == 2) {
    log_message();
    return &hier2;
  }
  if (kind == 3) {
    log_message();
    return &hier3;
  }
  log_message();
  return nullptr;
}

int one_load_bad() {
  Hier* h = load();
  return h->size;
}

// the second call used to keep the exits of the first one and lose the null return
int two_loads_bad() {
  Hier* src = load();
  Hier* dst = load();
  return src->size + dst->size;
}

int two_loads_ok() {
  Hier* src = load();
  Hier* dst = load();
  if (src == nullptr || dst == nullptr) {
    return 0;
  }
  return src->size + dst->size;
}

// an exit that every path takes still ends every path
int two_loads_then_exit_ok() {
  Hier* src = load();
  Hier* dst = load();
  report_error("always");
  Hier* none = nullptr;
  return src->size + dst->size + none->size;
}

// the same shapes with an exit site per path: no exit repeats another, so they all keep their
// place and the null returns still do not fit
Hier* load_source() {
  int kind = next_kind();
  if (kind == 1) {
    if (setting(1) < 0) {
      report_error("source 1.1");
    }
    if (setting(2) < 0) {
      report_error("source 1.2");
    }
    if (setting(3) < 0) {
      report_error("source 1.3");
    }
    return &hier1;
  }
  if (kind == 2) {
    if (setting(1) < 0) {
      report_error("source 2.1");
    }
    if (setting(2) < 0) {
      report_error("source 2.2");
    }
    if (setting(3) < 0) {
      report_error("source 2.3");
    }
    return &hier2;
  }
  if (kind == 3) {
    if (setting(1) < 0) {
      report_error("source 3.1");
    }
    if (setting(2) < 0) {
      report_error("source 3.2");
    }
    if (setting(3) < 0) {
      report_error("source 3.3");
    }
    return &hier3;
  }
  if (setting(1) < 0) {
    report_error("source 4.1");
  }
  if (setting(2) < 0) {
    report_error("source 4.2");
  }
  if (setting(3) < 0) {
    report_error("source 4.3");
  }
  return nullptr;
}

Hier* load_target() {
  int kind = next_kind();
  if (kind == 1) {
    if (setting(1) < 0) {
      report_error("target 1.1");
    }
    if (setting(2) < 0) {
      report_error("target 1.2");
    }
    if (setting(3) < 0) {
      report_error("target 1.3");
    }
    return &hier1;
  }
  if (kind == 2) {
    if (setting(1) < 0) {
      report_error("target 2.1");
    }
    if (setting(2) < 0) {
      report_error("target 2.2");
    }
    if (setting(3) < 0) {
      report_error("target 2.3");
    }
    return &hier2;
  }
  if (kind == 3) {
    if (setting(1) < 0) {
      report_error("target 3.1");
    }
    if (setting(2) < 0) {
      report_error("target 3.2");
    }
    if (setting(3) < 0) {
      report_error("target 3.3");
    }
    return &hier3;
  }
  if (setting(1) < 0) {
    report_error("target 4.1");
  }
  if (setting(2) < 0) {
    report_error("target 4.2");
  }
  if (setting(3) < 0) {
    report_error("target 4.3");
  }
  return nullptr;
}

int distinct_exit_sites_bad_FN() {
  Hier* src = load_source();
  Hier* dst = load_target();
  return src->size + dst->size;
}

// a throw is not a fatal exit: a handler may still catch it
struct BadSetting {};

void check_setting_throws(int index) {
  if (setting(index) < 0) {
    throw BadSetting{};
  }
}

void log_message_throws() {
  check_setting_throws(1);
  check_setting_throws(2);
  check_setting_throws(3);
}

Hier* load_throws() {
  int kind = next_kind();
  if (kind == 1) {
    log_message_throws();
    return &hier1;
  }
  if (kind == 2) {
    log_message_throws();
    return &hier2;
  }
  if (kind == 3) {
    log_message_throws();
    return &hier3;
  }
  log_message_throws();
  return nullptr;
}

int two_loads_throws_bad() {
  Hier* src = load_throws();
  Hier* dst = load_throws();
  return src->size + dst->size;
}

} // namespace fatal_exit_crowding
