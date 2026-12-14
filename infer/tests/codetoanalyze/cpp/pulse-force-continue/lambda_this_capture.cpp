/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <mutex>
#include <optional>

extern "C" {
int open(const char* path, int flags, ...);
int close(int fd);
}

bool next_step(); // declared only

namespace lambda_this_capture {

// with --pulse-force-continue, a call whose callee has no applicable spec is treated as unknown:
// these check that a lambda using [this] as the enclosing object has one
struct Self {
  int x = 0;

  void set_x_by_ref_capture() {
    auto f = [&]() { x = 5; };
    f();
  }

  Self* self_by_this_capture() {
    Self* p = nullptr;
    auto f = [this, &p]() { p = this; };
    f();
    return p;
  }

  Self* self_via_local() {
    Self* p = nullptr;
    Self* self = this;
    auto f = [&]() { p = self; };
    f();
    return p;
  }
};

void member_write_seen_ok() {
  Self o;
  o.set_x_by_ref_capture();
  if (o.x != 5) {
    int* q = nullptr;
    *q = 1;
  }
}

void self_by_this_capture_ok() {
  Self o;
  if (o.self_by_this_capture() != &o) {
    int* q = nullptr;
    *q = 1;
  }
}

void self_via_local_bad() {
  Self o;
  if (o.self_via_local() == &o) {
    int* q = nullptr;
    *q = 1;
  }
}

class Fd final {
 public:
  Fd() {}
  explicit Fd(int fd) : fd_(fd) {}
  ~Fd() { reset(); }
  Fd(const Fd&) = delete;
  Fd& operator=(Fd&& other) noexcept {
    int fd = other.fd_;
    other.fd_ = -1;
    reset();
    fd_ = fd;
    return *this;
  }
  void reset() {
    if (fd_ != -1) {
      close(fd_);
    }
    fd_ = -1;
  }
  bool ok() const { return fd_ >= 0; }

 private:
  int fd_ = -1;
};

struct Files {
  Fd a_;
  bool open_files() {
    a_ = Fd(open("/a", 1));
    return a_.ok();
  }
};

// a shared object owns itself through a weak reference filled by a lambda using [this]
class SelfOwned {
 public:
  virtual ~SelfOwned() {}
  std::shared_ptr<SelfOwned> ref() {
    std::shared_ptr<SelfOwned> owner = self_.lock();
    std::call_once(flag_, [&]() { self_ = owner = std::shared_ptr<SelfOwned>(this); });
    return owner;
  }
  template <class T>
  static std::shared_ptr<T> make() {
    T* t = new T();
    return std::static_pointer_cast<T>(t->ref());
  }

 private:
  std::once_flag flag_;
  std::weak_ptr<SelfOwned> self_;
};

class Device : public SelfOwned, public Files {};

std::optional<std::shared_ptr<Device>> make_device_ok() {
  std::shared_ptr<Device> d = SelfOwned::make<Device>();
  if (!d->open_files()) {
    return std::nullopt;
  }
  if (!next_step()) {
    return std::nullopt;
  }
  return d;
}

bool raw_fd_leak_bad() {
  int fd = open("/a", 1);
  if (fd < 0) {
    return false;
  }
  return next_step();
}

} // namespace lambda_this_capture
