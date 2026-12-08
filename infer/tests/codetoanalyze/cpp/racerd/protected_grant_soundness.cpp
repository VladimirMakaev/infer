/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <mutex>

// Each helper below has a locked call from outside the methods of its class, and still races: the
// lock is not the one held at the helper's access, or the helper is also run in a way the recorded
// calls do not show. Each stays reported.
namespace protected_grant_soundness {

// The mutex is released under another name before the call.
namespace aliased_release {
class Target {
 public:
  void write(int value) {
    std::lock_guard<std::mutex> guard(mu_);
    value_ = value;
  }
  int run_bad();

 protected:
  int helper_bad() { return value_; }

 private:
  std::mutex mu_;
  int value_ = 0;
  friend int read(Target&, std::mutex&);
};

int read(Target& object, std::mutex& alias) {
  object.mu_.lock();
  alias.unlock();
  return object.helper_bad();
}

int Target::run_bad() { return read(*this, mu_); }
} // namespace aliased_release

// The lock field is a pointer, reassigned while the old mutex is held.
namespace field_rebind {
class Target {
 public:
  Target(std::mutex& first) : mu_(&first) {}
  void write(int value) {
    std::lock_guard<std::mutex> guard(*mu_);
    value_ = value;
  }

 protected:
  int helper_bad() { return value_; }

 private:
  std::mutex* mu_;
  int value_ = 0;
  friend int read(Target&, std::mutex&);
};

int read(Target& object, std::mutex& other) {
  std::lock_guard<std::mutex> guard(*object.mu_);
  object.mu_ = &other;
  return object.helper_bad();
}
} // namespace field_rebind

// The lock field is a pointer that another method retargets: the mutex the caller holds need not
// be the one the writer takes (and the pointer itself is read and written racily).
namespace pointer_field {
class Target {
 public:
  Target(std::mutex& first) : mu_(&first) {}
  void retarget_bad(std::mutex& other) {
    std::lock_guard<std::mutex> guard(*mu_);
    mu_ = &other;
  }
  void write_bad(int value) {
    std::lock_guard<std::mutex> guard(*mu_);
    value_ = value;
  }

 protected:
  int helper_bad() { return value_; }

 private:
  std::mutex* mu_;
  int value_ = 0;
  friend int read(Target&);
};

int read(Target& object) {
  std::lock_guard<std::mutex> guard(*object.mu_);
  return object.helper_bad();
}
} // namespace pointer_field

// The pointer to the object is reassigned after its mutex is locked: the helper runs on another
// object, whose mutex is not held.
namespace receiver_rebind {
class Target {
 public:
  void write(int value) {
    std::lock_guard<std::mutex> guard(mu_);
    value_ = value;
  }

 protected:
  int helper_bad() { return value_; }

 private:
  std::mutex mu_;
  int value_ = 0;
  friend int read(Target*, Target*);
};

int read(Target* first, Target* second) {
  Target* object = first;
  std::lock_guard<std::mutex> guard(object->mu_);
  object = second;
  return object->helper_bad();
}
} // namespace receiver_rebind

// The helper gives the mutex back around its access.
namespace release_in_helper {
class Target {
 public:
  void write(int value) {
    std::lock_guard<std::mutex> guard(mu_);
    value_ = value;
  }

 protected:
  int helper_bad() {
    mu_.unlock();
    int result = value_;
    mu_.lock();
    return result;
  }

 private:
  std::mutex mu_;
  int value_ = 0;
  friend int read(Target&);
};

int read(Target& object) {
  std::lock_guard<std::mutex> guard(object.mu_);
  return object.helper_bad();
}
} // namespace release_in_helper

// A callee makes the deferred guard hold another mutex before it is locked.
namespace guard_rebind {
class Target {
 public:
  void write(int value) {
    std::lock_guard<std::mutex> guard(mu_);
    value_ = value;
  }

 protected:
  int helper_bad() { return value_; }

 private:
  std::mutex mu_;
  int value_ = 0;
  friend int read(Target&, std::mutex&);
};

void rebind(std::unique_lock<std::mutex>& guard, std::mutex& other) {
  guard = std::unique_lock<std::mutex>(other, std::defer_lock);
}

int read(Target& object, std::mutex& other) {
  std::unique_lock<std::mutex> guard(object.mu_, std::defer_lock);
  rebind(guard, other);
  guard.lock();
  return object.helper_bad();
}
} // namespace guard_rebind

// One branch calls the helper unlocked and then does not return, the other calls it locked.
namespace before_throw {
[[noreturn]] void fail() { throw 1; }

class Target {
 public:
  void write(int value) {
    std::lock_guard<std::mutex> guard(mu_);
    value_ = value;
  }

 protected:
  int helper_bad() { return value_; }

 private:
  std::mutex mu_;
  int value_ = 0;
  friend int read(Target&, bool);
};

int read(Target& object, bool throw_now) {
  if (throw_now) {
    if (object.helper_bad())
      fail();
    std::abort();
  }
  std::lock_guard<std::mutex> guard(object.mu_);
  return object.helper_bad();
}
} // namespace before_throw

// The helper is also called, unlocked, through a pointer to member.
namespace member_pointer {
class Target {
 public:
  using Reader = int (Target::*)();
  static Reader reader() { return &Target::helper_bad; }

  void write(int value) {
    std::lock_guard<std::mutex> guard(mu_);
    value_ = value;
  }

 protected:
  int helper_bad() { return value_; }

 private:
  std::mutex mu_;
  int value_ = 0;
  friend int read_locked(Target&);
};

int read_locked(Target& object) {
  std::lock_guard<std::mutex> guard(object.mu_);
  return object.helper_bad();
}

int read_unlocked(Target& object) { return (object.*Target::reader())(); }
} // namespace member_pointer

// A virtual call releases the mutex through an override before the helper's call.
namespace dispatch {
class Callback {
 public:
  virtual void run(std::mutex&) {}
};

class Releases : public Callback {
 public:
  void run(std::mutex& mu) override { mu.unlock(); }
};

class Target {
 public:
  void write(int value) {
    std::lock_guard<std::mutex> guard(mu_);
    value_ = value;
  }

 protected:
  int helper_bad() { return value_; }

 private:
  std::mutex mu_;
  int value_ = 0;
  friend int read(Target&, Callback&);
};

int read(Target& object, Callback& callback) {
  object.mu_.lock();
  callback.run(object.mu_);
  return object.helper_bad();
}

int start(Target& object) {
  Releases callback;
  return read(object, callback);
}
} // namespace dispatch

// The writer takes another mutex, only when try_lock() succeeds.
namespace conditional_writer {
std::mutex writer_mutex;

class Target {
 public:
  void write(int value) {
    if (writer_mutex.try_lock()) {
      value_ = value;
      writer_mutex.unlock();
    }
  }

 protected:
  int helper_bad() { return value_; }

 private:
  std::mutex mu_;
  int value_ = 0;
  friend int read(Target&);
};

int read(Target& object) {
  std::lock_guard<std::mutex> guard(object.mu_);
  return object.helper_bad();
}
} // namespace conditional_writer

// The same aliased release, called from a function outside the class: no method of the class
// takes another lock, so only the release itself shows that the mutex is gone.
namespace aliased_release_outside {
class Target {
 public:
  void write(int value) {
    std::lock_guard<std::mutex> guard(mu_);
    value_ = value;
  }

 protected:
  int helper_bad() { return value_; }

 private:
  std::mutex mu_;
  int value_ = 0;
  friend int run(Target&);
  friend int read(Target&, std::mutex&);
};

int read(Target& object, std::mutex& alias) {
  object.mu_.lock();
  alias.unlock();
  return object.helper_bad();
}

int run(Target& object) { return read(object, object.mu_); }
} // namespace aliased_release_outside

} // namespace protected_grant_soundness
