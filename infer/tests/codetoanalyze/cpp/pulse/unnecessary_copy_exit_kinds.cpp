/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <csetjmp>
#include <cstdlib>
#include <map>
#include <memory>
#include <string>

// A path that ends in an exit carries what it did forward, whatever the kind of the exit: a copy
// made on it is unnecessary, or necessary, exactly as on a path that returns. Each function also
// has a path that returns, otherwise only copies into intermediates would be reported.
namespace copy_exit_kinds {

std::jmp_buf env;
[[noreturn]] void die(); // no body: a fatal exit
void use(int x); // no body

[[noreturn]] void fail_somehow(bool fatal) {
  if (fatal) {
    die();
  }
  std::longjmp(env, 1);
}

struct Holder {
  std::map<int, std::string> table_;

  void copy_then_fatal_exit_bad(bool ready) {
    if (!ready) {
      return;
    }
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    table_ = fresh;
    die();
  }

  void copy_then_normal_exit_bad(bool ready) {
    if (!ready) {
      return;
    }
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    table_ = fresh;
    exit(0);
  }

  void copy_then_unknown_exit_bad(bool ready) {
    if (!ready) {
      return;
    }
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    table_ = fresh;
    std::longjmp(env, 1);
  }

  void copy_then_fatal_or_unknown_exit_bad(bool ready, bool fatal) {
    if (!ready) {
      return;
    }
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    table_ = fresh;
    if (fatal) {
      die();
    }
    std::longjmp(env, 1);
  }

  void copy_then_call_that_always_exits_bad(bool ready, bool fatal) {
    if (!ready) {
      return;
    }
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    table_ = fresh;
    fail_somehow(fatal);
  }

  // the source is read after the copy, on the path that exits
  void copy_then_read_then_exits_ok(bool ready, bool fatal) {
    if (!ready) {
      return;
    }
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    table_ = fresh;
    use(static_cast<int>(fresh.size()));
    fail_somehow(fatal);
  }
};

// the copy is modified on the path that exits, so it is needed whatever the other path does
int copy_modified_then_normal_exit_ok(const std::string& text, bool stop) {
  std::string copy = text;
  if (stop) {
    copy.append("!");
    use(static_cast<int>(copy.size()));
    exit(1);
  }
  return static_cast<int>(copy.size());
}

int copy_modified_then_unknown_exit_ok(const std::string& text, bool stop) {
  std::string copy = text;
  if (stop) {
    copy.append("!");
    use(static_cast<int>(copy.size()));
    std::longjmp(env, 1);
  }
  return static_cast<int>(copy.size());
}

int copy_modified_then_fatal_exit_ok(const std::string& text, bool stop) {
  std::string copy = text;
  if (stop) {
    copy.append("!");
    use(static_cast<int>(copy.size()));
    die();
  }
  return static_cast<int>(copy.size());
}

// control: not modified on any path
int copy_then_normal_exit_on_one_path_bad(const std::string& text, bool stop) {
  std::string copy = text;
  if (stop) {
    use(static_cast<int>(copy.size()));
    exit(1);
  }
  return static_cast<int>(copy.size());
}

// Constructing a shared_ptr from an expired weak_ptr throws, which Pulse models as an exit of
// unknown kind. Pulse does not analyse exception handlers, so it does not see the handler change
// the copy, made only on the throwing path.
int FP_copy_then_caught_throw_modified_in_handler_ok(const std::string& text, bool b) {
  if (b) {
    std::string copy = text;
    try {
      std::weak_ptr<int> expired;
      std::shared_ptr<int> shared(expired);
      use(*shared);
    } catch (...) {
      copy.append("!");
    }
    return static_cast<int>(copy.size());
  }
  return 0;
}

// control: the handler does not touch the copy
int copy_then_caught_throw_bad(const std::string& text, bool b) {
  if (b) {
    std::string copy = text;
    try {
      std::weak_ptr<int> expired;
      std::shared_ptr<int> shared(expired);
      use(*shared);
    } catch (...) {
      use(1);
    }
    return static_cast<int>(copy.size());
  }
  return 0;
}

} // namespace copy_exit_kinds
