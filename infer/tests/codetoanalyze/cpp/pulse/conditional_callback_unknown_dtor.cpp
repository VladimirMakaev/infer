/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Minimal std::function interface whose destructor is declared but not
// defined, as for a <functional> whose bodies are not captured: destroying a
// temporary std::function is then a call to an unknown procedure.
namespace std {
template <class Signature>
class function;

template <class Result, class... Args>
class function<Result(Args...)> {
 public:
  template <class Callable>
  function(Callable&& callable) {}
  ~function();
  Result operator()(Args...) const;

 private:
  void* target_;
};
} // namespace std

namespace conditional_callback_unknown_dtor {
// The result type is declared in this file, so no other test's definition of
// std::function provides the destructor declared above.
enum Status { kOk };
using Callback = std::function<Status(const char*, unsigned)>;

struct View {
  unsigned size_;
  const char* data_;

  int readWith(Callback&& callback) {
    if (size_ == 0)
      return callback(nullptr, 0);
    return callback(data_, size_);
  }

  int member_guard_ok(char* out) {
    if (size_ == 0)
      return 0;
    return readWith([out](const char* chunk, unsigned) {
      *out = *chunk;
      return kOk;
    });
  }

  int member_unguarded_bad(char* out) {
    return readWith([out](const char* chunk, unsigned) {
      *out = *chunk;
      return kOk;
    });
  }

  int member_mutated_bad(char* out) {
    if (size_ == 0)
      return 0;
    size_ = 0;
    return readWith([out](const char* chunk, unsigned) {
      *out = *chunk;
      return kOk;
    });
  }
};

int param_guard_ok(View& view, char* out) {
  if (view.size_ == 0)
    return 0;
  return view.readWith([out](const char* chunk, unsigned) {
    *out = *chunk;
    return kOk;
  });
}

int param_unguarded_bad(View& view, char* out) {
  return view.readWith([out](const char* chunk, unsigned) {
    *out = *chunk;
    return kOk;
  });
}

struct Reader {
  unsigned size;
  const char* data;

  int dispatch(Callback&& callback) const {
    if (size == 0)
      return callback(nullptr, 0);
    return callback(data, size);
  }
};

int guarded_ok(const Reader& reader, char* out) {
  if (reader.size == 0)
    return 0;
  return reader.dispatch([out](const char* chunk, unsigned) {
    *out = *chunk;
    return kOk;
  });
}

int unknown_size_bad(const Reader& reader, char* out) {
  return reader.dispatch([out](const char* chunk, unsigned) {
    *out = *chunk;
    return kOk;
  });
}

int forward(const Reader& reader, Callback&& callback) {
  return reader.dispatch(static_cast<Callback&&>(callback));
}

int nested_guard_ok(const Reader& reader, char* out) {
  if (reader.size == 0)
    return 0;
  return forward(reader, [out](const char* chunk, unsigned) {
    *out = *chunk;
    return kOk;
  });
}

int empty_bad(char* out) { return unknown_size_bad(Reader{0, nullptr}, out); }

int nonzero_null_bad(char* out) { return guarded_ok(Reader{1, nullptr}, out); }

extern void opaque(Callback&);

// Unknown code that received the callback may call it with a null chunk.
int opaque_after_bad(const Reader& reader, char* out) {
  if (reader.size == 0)
    return 0;
  Callback callback([out](const char* chunk, unsigned) {
    *out = *chunk;
    return kOk;
  });
  int result = reader.dispatch(static_cast<Callback&&>(callback));
  opaque(callback);
  return result;
}

struct Counter {
  Counter(const Counter& other);
  ~Counter();
  int count;
};

// The closure captures a value whose copy is not trivial. The wrapper's
// destruction is then not trusted, and the refuted report is still filed.
int FP_nontrivial_capture_guarded_ok(const Reader& reader,
                                     const Counter& counter,
                                     char* out) {
  if (reader.size == 0)
    return 0;
  return reader.dispatch([out, counter](const char* chunk, unsigned) {
    *out = *chunk;
    return static_cast<Status>(counter.count);
  });
}
} // namespace conditional_callback_unknown_dtor
