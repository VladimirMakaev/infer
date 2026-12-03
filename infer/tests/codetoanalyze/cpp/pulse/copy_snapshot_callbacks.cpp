/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <functional>
#include <string>
#include <vector>

// A copy of state the frame does not own, read after a callback whose code is not known, may be a
// deliberate snapshot: the callback can reach that state and change it, so a reference would not
// read the value the copy preserved.
namespace copy_snapshot_callbacks {

struct Entry {
  std::string name;
  bool hit;
};

std::vector<Entry> make_entries();
void read_entries(const std::vector<Entry>& entries);
void log_progress();
void use(int value);

class Registry {
  std::vector<Entry> entries_;
  std::vector<int> pending_releases_;
  std::vector<int> pending_captures_;
  std::function<void(const Entry&)> on_hit_;

 public:
  // iterated while a stored callback runs
  void notify_snapshot_ok() {
    auto snapshot = entries_;
    for (const auto& entry : snapshot) {
      if (entry.hit) {
        on_hit_(entry);
      }
    }
  }

  void notify_snapshot_function_pointer_ok(void (*on_hit)(const Entry&)) {
    auto snapshot = entries_;
    for (const auto& entry : snapshot) {
      if (entry.hit) {
        on_hit(entry);
      }
    }
  }

  void read_after_callback_ok(const std::function<void()>& done) {
    auto snapshot = entries_;
    done();
    read_entries(snapshot);
  }

  // the callback runs only after the last read of the copy
  void callback_after_last_read_bad() {
    auto snapshot = entries_;
    read_entries(snapshot);
    on_hit_(Entry{});
  }

  // a callback cannot reach a source the frame owns
  void frame_owned_source_bad() {
    std::vector<Entry> local = make_entries();
    auto copy = local;
    on_hit_(Entry{});
    read_entries(copy);
  }

  // a call to a function, even one without a body, is not a callback
  void plain_unknown_call_bad() {
    auto snapshot = entries_;
    log_progress();
    read_entries(snapshot);
  }

  // the callable is known, so the analysis sees what it does
  void resolved_lambda_bad() {
    std::function<void()> done = [] {};
    auto snapshot = entries_;
    done();
    read_entries(snapshot);
  }

  // the first copy is no longer read once the callback runs and stays reported; the second one
  // is iterated while the callback runs and is silent
  void prepare_pending_bad(const std::function<int(int)>& resolve) {
    const auto releases = pending_releases_;
    const auto captures = pending_captures_;
    for (int release : releases) {
      use(release);
    }
    for (int capture : captures) {
      use(resolve(capture));
    }
  }
};

} // namespace copy_snapshot_callbacks
