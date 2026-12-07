/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// libstdc++ as captured when its header bodies are not translated (--skip-translation-headers): the
// lock guards and mutexes below are declared only, as are the std::string members. Do not include
// standard headers: libc++ defines all of these names itself.
namespace std {
template <class C>
struct char_traits {};
template <class T>
class allocator {};
template <class C, class T = char_traits<C>, class A = allocator<C>>
class basic_string {
 public:
  basic_string(const C* s);
  basic_string(const basic_string& other);
  ~basic_string();
};
using string = basic_string<char>;
template <class C, class T, class A>
bool operator==(const basic_string<C, T, A>& lhs,
                const basic_string<C, T, A>& rhs);

class mutex {
 public:
  void lock();
  void unlock();
};
class recursive_mutex {
 public:
  void lock();
  void unlock();
};
class shared_mutex {
 public:
  void lock();
  void unlock();
  bool try_lock();
  void lock_shared();
  void unlock_shared();
};
struct adopt_lock_t {
  explicit adopt_lock_t() = default;
};
constexpr adopt_lock_t adopt_lock{};

template <class M>
class lock_guard {
 public:
  explicit lock_guard(M& m);
  lock_guard(M& m, adopt_lock_t);
  ~lock_guard();
};
template <class... Ms>
class scoped_lock {
 public:
  explicit scoped_lock(Ms&... ms);
  explicit scoped_lock(adopt_lock_t, Ms&... ms);
  ~scoped_lock();
};
} // namespace std

namespace lock_models_libstdcxx {

// An unknown call withholds the content proof that tells two strings made from one literal are
// equal, so each test compares two such strings after the lock operations under test and
// dereferences null only if they differ.

int no_lock_ok() {
  std::string a("key");
  std::string b("key");
  int* p = nullptr;
  if (a == b) {
    return 0;
  }
  return *p;
}

int lock_guard_ok(std::mutex& m) {
  std::string a("key");
  std::string b("key");
  int* p = nullptr;
  { std::lock_guard<std::mutex> guard(m); }
  if (a == b) {
    return 0;
  }
  return *p;
}

int lock_guard_adopt_lock_ok(std::mutex& m) {
  std::string a("key");
  std::string b("key");
  int* p = nullptr;
  { std::lock_guard<std::mutex> guard(m, std::adopt_lock); }
  if (a == b) {
    return 0;
  }
  return *p;
}

int scoped_lock_no_mutex_ok() {
  std::string a("key");
  std::string b("key");
  int* p = nullptr;
  { std::scoped_lock<> guard; }
  if (a == b) {
    return 0;
  }
  return *p;
}

int scoped_lock_one_mutex_ok(std::mutex& m) {
  std::string a("key");
  std::string b("key");
  int* p = nullptr;
  { std::scoped_lock<std::mutex> guard(m); }
  if (a == b) {
    return 0;
  }
  return *p;
}

int scoped_lock_two_mutexes_ok(std::mutex& m, std::shared_mutex& s) {
  std::string a("key");
  std::string b("key");
  int* p = nullptr;
  { std::scoped_lock<std::mutex, std::shared_mutex> guard(m, s); }
  if (a == b) {
    return 0;
  }
  return *p;
}

int scoped_lock_adopt_lock_ok(std::mutex& m, std::recursive_mutex& r) {
  std::string a("key");
  std::string b("key");
  int* p = nullptr;
  {
    std::scoped_lock<std::mutex, std::recursive_mutex> guard(std::adopt_lock, m,
                                                             r);
  }
  if (a == b) {
    return 0;
  }
  return *p;
}

int shared_mutex_lock_unlock_ok(std::shared_mutex& s) {
  std::string a("key");
  std::string b("key");
  int* p = nullptr;
  s.lock_shared();
  s.unlock_shared();
  s.lock();
  s.unlock();
  if (a == b) {
    return 0;
  }
  return *p;
}

// The comparison is not modelled away: different strings still reach the dereference.
int lock_guard_different_strings_bad(std::mutex& m) {
  std::string a("key");
  std::string b("other");
  int* p = nullptr;
  { std::lock_guard<std::mutex> guard(m); }
  if (a == b) {
    return 0;
  }
  return *p;
}

// try_lock returns a result and stays an unknown call.
int FP_shared_mutex_try_lock_ok(std::shared_mutex& s) {
  std::string a("key");
  std::string b("key");
  int* p = nullptr;
  if (s.try_lock()) {
    s.unlock();
  }
  if (a == b) {
    return 0;
  }
  return *p;
}

struct UserMutex {
  int* owner;
  void lock() { *owner = 1; }
  void unlock() {}
};

// A guard over another mutex type stays an unknown call: its lock() can have effects.
int FP_user_mutex_lock_guard_ok(UserMutex& m) {
  std::string a("key");
  std::string b("key");
  int* p = nullptr;
  { std::lock_guard<UserMutex> guard(m); }
  if (a == b) {
    return 0;
  }
  return *p;
}

// One mutex of another type is enough to keep the guard an unknown call.
int FP_scoped_lock_with_user_mutex_ok(std::mutex& m, UserMutex& u) {
  std::string a("key");
  std::string b("key");
  int* p = nullptr;
  { std::scoped_lock<std::mutex, UserMutex> guard(m, u); }
  if (a == b) {
    return 0;
  }
  return *p;
}

// A user mutex's own lock() is still analysed.
void user_mutex_lock_bad() {
  UserMutex m{nullptr};
  m.lock();
}

} // namespace lock_models_libstdcxx

namespace other {
template <class M>
class lock_guard {
 public:
  explicit lock_guard(M& m);
  ~lock_guard();
};
} // namespace other

namespace lock_models_libstdcxx {

// Only std's guards are modelled.
int FP_other_lock_guard_ok(std::mutex& m) {
  std::string a("key");
  std::string b("key");
  int* p = nullptr;
  { other::lock_guard<std::mutex> guard(m); }
  if (a == b) {
    return 0;
  }
  return *p;
}

struct State {
  std::mutex mutex;
  std::shared_mutex shared;
  int* field;
  int value;
};

int null_field_after_lock_guard_bad(State* s) {
  s->field = nullptr;
  std::lock_guard<std::mutex> guard(s->mutex);
  return *s->field;
}

int live_field_after_scoped_lock_ok(State* s) {
  int x = 0;
  s->field = &x;
  std::scoped_lock<std::mutex> guard(s->mutex);
  return *s->field;
}

int deleted_owner_after_lock_guard_bad() {
  State* s = new State;
  delete s;
  { std::lock_guard<std::mutex> guard(s->mutex); }
  return s->value;
}

int deleted_owner_after_lock_shared_bad() {
  State* s = new State;
  delete s;
  s->shared.lock_shared();
  return s->value;
}

void null_owner_lock_guard_bad() {
  State* s = nullptr;
  std::lock_guard<std::mutex> guard(s->mutex);
}

void null_owner_lock_shared_bad() {
  State* s = nullptr;
  s->shared.lock_shared();
}

} // namespace lock_models_libstdcxx

namespace lock_models_libstdcxx {

// While a thread waits for a lock, others may change what they can reach. Here the key published
// before the release may have been replaced by the time the lock is taken again, so the string
// reached through the shared field is not proven equal to the local one.
struct Published {
  std::shared_mutex mutex;
  const std::string* key;
};

int republished_key_bad(Published& state) {
  std::string original("key");
  std::string expected("key");
  state.mutex.lock();
  state.key = &original;
  state.mutex.unlock();
  state.mutex.lock_shared();
  if (expected == *state.key) {
    state.mutex.unlock_shared();
    return 0;
  }
  state.mutex.unlock_shared();
  int* p = nullptr;
  return *p;
}

struct Guarded {
  std::mutex mutex;
  const std::string* key;
};

int republished_key_lock_guard_bad(Guarded& state) {
  std::string original("key");
  std::string expected("key");
  {
    std::lock_guard<std::mutex> guard(state.mutex);
    state.key = &original;
  }
  std::scoped_lock<std::mutex> guard(state.mutex);
  if (expected == *state.key) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

void publish(Published& state, const std::string& key) {
  state.mutex.lock();
  state.key = &key;
  state.mutex.unlock();
}

bool matches(Published& state, const std::string& expected) {
  state.mutex.lock_shared();
  bool same = expected == *state.key;
  state.mutex.unlock_shared();
  return same;
}

// The same handoff across calls: the comparison is in a callee, after its own acquisition.
int republished_key_compared_in_callee_bad(Published& state) {
  std::string original("key");
  std::string expected("key");
  publish(state, original);
  if (matches(state, expected)) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

const std::string* read_key(Published& state) {
  state.mutex.lock_shared();
  const std::string* key = state.key;
  state.mutex.unlock_shared();
  return key;
}

// ...and in the caller, after a callee acquired the lock.
int republished_key_compared_in_caller_bad(Published& state) {
  std::string original("key");
  std::string expected("key");
  publish(state, original);
  const std::string* key = read_key(state);
  if (expected == *key) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

} // namespace lock_models_libstdcxx
