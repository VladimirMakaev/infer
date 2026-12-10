/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>

// A protected helper whose callers in the class all hold the lock is credited with it, and its
// unprotected accesses are dropped. A class declared inside the helper's class can name the helper
// too, so a public method of such a class is an entry point like a public method of the class:
// when it reaches the helper without the lock, the helper's access is kept and races with post().
namespace protected_nested_callers {

// Two levels down.
class TwoLevels {
 public:
  struct Outer {
    struct Inner {
      void push(int x) { owner->push_bad(x); }
      TwoLevels* owner;
    };
  };

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    push_bad(x);
  }

 protected:
  void push_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// In a class template.
template <typename T>
class InTemplate {
 public:
  struct Data {
    void push(T x) { owner->push_bad(x); }
    InTemplate* owner;
  };

  void post(T x) {
    std::lock_guard<std::mutex> lock(mutex_);
    push_bad(x);
  }

 protected:
  void push_bad(T x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  T x_{};
  T last_{};
};

void use_in_template(InTemplate<int>& queue, InTemplate<int>::Data& data) {
  queue.post(1);
  data.push(2);
}

namespace {

// In an anonymous namespace.
class Anonymous {
 public:
  struct Data {
    void push(int x) { owner->push_bad(x); }
    Anonymous* owner;
  };

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    push_bad(x);
  }

 protected:
  void push_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

} // namespace

// Through a lambda that the nested method runs itself, without the lock.
class ThroughLambda {
 public:
  struct Data {
    void push(int x) {
      auto run = [](ThroughLambda* target, int y) { target->push_bad(y); };
      run(owner, x);
    }
    ThroughLambda* owner;
  };

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    push_bad(x);
  }

 protected:
  void push_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// Known false negative: the same through a lambda that captures the nested object. The lambda
// object is local to the method, and accesses through what it captures count as owned by the
// method, so the call leaves no access to keep and the race is missed.
class ThroughCapture {
 public:
  struct Data {
    void push(int x) {
      auto run = [this, x]() { owner->FN_push_bad(x); };
      run();
    }
    ThroughCapture* owner;
  };

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    FN_push_bad(x);
  }

 protected:
  void FN_push_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// The nested method takes the lock itself. Must stay silent.
class LockedNested {
 public:
  struct Data {
    void push(int x) {
      std::lock_guard<std::mutex> lock(owner->mutex_);
      owner->push_ok(x);
    }
    LockedNested* owner;
  };

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    push_ok(x);
  }

 protected:
  void push_ok(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// A protected or private method of the nested class is no entry point: only that class can call
// it, and it never does. Must stay silent.
class NonPublicNested {
 public:
  struct Data {
   protected:
    void push_protected(int x) { owner->push_ok(x); }

   private:
    void push_private(int x) { owner->push_ok(x); }

   public:
    NonPublicNested* owner;
  };

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    push_ok(x);
  }

 protected:
  void push_ok(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// The nested method calls the helper on an object taken by value, a copy that no other thread can
// reach. Must stay silent.
class NestedByValueCopy {
 public:
  struct Data {
    void push(NestedByValueCopy copy, int x) { copy.push_ok(x); }
  };

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    push_ok(x);
  }

 protected:
  void push_ok(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// A class local to a method is used where the method's trace sees it, like a lambda: here under
// the lock. Must stay silent.
class LocalClassUnderLock {
 public:
  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    struct Runner {
      void run(LocalClassUnderLock* owner, int x) { owner->push_ok(x); }
    };
    push_ok(x);
    Runner runner;
    runner.run(this, x);
  }

 protected:
  void push_ok(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// The same with a member function named like a member type of the class, and the local class in
// that function. Must stay silent.
class LocalClassBesideMemberType final {
 public:
  struct post {};
  struct post type_for_capture;

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    struct Runner {
      void run(LocalClassBesideMemberType* owner, int x) { owner->push_ok(x); }
    };
    push_ok(x);
    Runner runner;
    runner.run(this, x);
  }

 protected:
  void push_ok(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// Through a specialization of a class template declared in the helper's class.
class TemplateBetween {
 public:
  template <typename T>
  struct Outer {
    struct Inner {
      void push(T x) { owner->push_bad(x); }
      TemplateBetween* owner;
    };
  };

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    push_bad(x);
  }

 protected:
  void push_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

void use_template_between(TemplateBetween::Outer<int>::Inner& inner) { inner.push(1); }

// Through a union declared in the helper's class.
class InUnion {
 public:
  union Middle {
    int raw;
    struct Nested {
      void push(InUnion* owner, int x) { owner->push_bad(x); }
    };
  };

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    push_bad(x);
  }

 protected:
  void push_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// Through a static method of a nested class that is never instantiated.
class StaticNested {
 public:
  struct Data {
    static void push(StaticNested* owner, int x) { owner->push_bad(x); }
  };

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    push_bad(x);
  }

 protected:
  void push_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// The nested class's constructor is private, open only to the class around it, and copying is
// deleted. Only post() creates a Task, under the lock, and lets none out, so no other code can call
// run(): the helper keeps its credit.
class ClosedTask final {
 public:
  class Task final {
   public:
    void run(int x) { owner_->push_ok(x); }

   private:
    friend class ClosedTask;
    explicit Task(ClosedTask* owner) : owner_(owner) {}
    Task(const Task&) = delete;
    Task& operator=(const Task&) = delete;
    ClosedTask* const owner_;
  };

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    push_ok(x);
    Task(this).run(x);
  }

 protected:
  void push_ok(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// The same with a Task that any code can create for any object, so the helper is reported.
class OpenTask final {
 public:
  struct Task {
    void run(int x) { owner->push_bad(x); }
    OpenTask* owner;
  };

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    push_bad(x);
    Task{this}.run(x);
  }

 protected:
  void push_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

// A private nested class is out of reach only until the class hands one out: task() returns one,
// so any code can call run() without the lock, and the helper is reported.
class ExposedPrivate final {
 public:
  auto task() { return Task{this}; }

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    push_bad(x);
  }

 protected:
  void push_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  struct Task {
    void run(int x) { owner->push_bad(x); }
    ExposedPrivate* owner;
  };

  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

class BefriendedTask;
void run_befriended_task(BefriendedTask* owner, int x);

// A private constructor opened to a function outside the class, which can create a Task for any
// object and run it without the lock, so the helper is reported.
class BefriendedTask final {
 public:
  class Task final {
   public:
    void run(int x) { owner_->push_bad(x); }

   private:
    friend void run_befriended_task(BefriendedTask* owner, int x);
    explicit Task(BefriendedTask* owner) : owner_(owner) {}
    BefriendedTask* const owner_;
  };

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    push_bad(x);
  }

 protected:
  void push_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

void run_befriended_task(BefriendedTask* owner, int x) { BefriendedTask::Task(owner).run(x); }

// Through a class declared in a partial specialization.
template <typename T>
class InPartialSpecialization;

template <typename T>
class InPartialSpecialization<T*> final {
 public:
  struct Task {
    void run(InPartialSpecialization* owner, int x) { owner->push_bad(x); }
  };

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    push_bad(x);
  }

 protected:
  void push_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

void use_partial_specialization(InPartialSpecialization<int*>& owner) {
  owner.post(0);
  InPartialSpecialization<int*>::Task{}.run(&owner, 1);
}

// Known false negative: the nested class calls the helper from its constructor, and only methods
// are asked, so the race is missed.
class NestedConstructor final {
 public:
  struct Task {
    Task(NestedConstructor& owner, int x) { owner.FN_push_bad(x); }
  };

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    FN_push_bad(x);
  }

 protected:
  void FN_push_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

void use_nested_constructor(NestedConstructor& owner) { NestedConstructor::Task(owner, 0); }

// Known false negative: a class local to a method is not asked, but the method returns an object of
// it, which any code can run without the lock, so the race is missed.
class EscapingLocal final {
 public:
  auto task() {
    struct Task {
      void run(int x) { owner->FN_push_bad(x); }
      EscapingLocal* owner;
    };
    return Task{this};
  }

  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    FN_push_bad(x);
  }

 protected:
  void FN_push_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

void use_escaping_local(EscapingLocal& owner) { owner.task().run(0); }

// Known false negative: a member class of one specialization calls the helper of another. It is
// no member class of that specialization, only its friend, and friends are not asked, so the race
// is missed.
template <typename T>
class FriendSpecialization;

template <>
class FriendSpecialization<int> {
 public:
  struct Data {
    void push(FriendSpecialization<float>* owner, int x);
  };
};

template <>
class FriendSpecialization<float> {
  friend struct FriendSpecialization<int>::Data;

 public:
  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    FN_push_bad(x);
  }

 protected:
  void FN_push_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

void FriendSpecialization<int>::Data::push(FriendSpecialization<float>* owner, int x) {
  owner->FN_push_bad(x);
}

// Known false negative: the class that calls the helper is declared inside a class derived from
// the helper's class. Only methods of derived classes and classes declared inside the helper's
// own class are asked, so the race is missed.
class NestedInDerivedBase {
 public:
  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    FN_push_bad(x);
  }

  virtual ~NestedInDerivedBase() = default;

 protected:
  void FN_push_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

class NestedInDerived : public NestedInDerivedBase {
 public:
  struct Data {
    void push(NestedInDerived* owner, int x) { owner->FN_push_bad(x); }
  };
};

// Known false negative: a friend class can call the helper too, but the type environment does not
// record friendship, so the race is missed.
class WithFriendClass {
  friend class Friend;

 public:
  void post(int x) {
    std::lock_guard<std::mutex> lock(mutex_);
    FN_push_bad(x);
  }

 protected:
  void FN_push_bad(int x) {
    last_ = x_;
    x_ = x;
  }

 private:
  std::mutex mutex_;
  int x_ = 0;
  int last_ = 0;
};

class Friend {
 public:
  void push(WithFriendClass* owner, int x) { owner->FN_push_bad(x); }
};

} // namespace protected_nested_callers
