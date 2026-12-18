/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A reader that passes a null chunk to its callback when it is empty, called
// by methods that return early when the reader is empty. The guard is on a
// member (this->size, or a member reached through a reference member) rather
// than on a parameter as in conditional_callback_libstdcxx.cpp.
//
// Minimal std::function interface, as in conditional_callback_libstdcxx.cpp,
// so that callable specialization is seen without libc++'s callable-management
// paths.
namespace std {
template <class Signature>
class function;

template <class Result, class... Args>
class function<Result(Args...)> {
 public:
  template <class Callable>
  function(Callable&& callable) {}
  ~function() {}
  Result operator()(Args...) const;

 private:
  void* target_;
};
} // namespace std

namespace conditional_callback_member {
using Callback = std::function<int(const char*, unsigned)>;

struct Reader {
  unsigned size;
  const char* data;

  int dispatch(Callback&& callback) const {
    if (size == 0)
      return callback(nullptr, 0);
    return callback(data, size);
  }

  int member_guard_ok(char* out) const {
    if (size == 0)
      return 0;
    return dispatch([out](const char* chunk, unsigned) {
      *out = *chunk;
      return 0;
    });
  }

  int member_unguarded_bad(char* out) const {
    return dispatch([out](const char* chunk, unsigned) {
      *out = *chunk;
      return 0;
    });
  }

  int member_guard_other_reader_bad(const Reader& other, char* out) const {
    if (other.size == 0)
      return 0;
    return dispatch([out](const char* chunk, unsigned) {
      *out = *chunk;
      return 0;
    });
  }

  int member_mutate_after_guard_bad(char* out) {
    if (size == 0)
      return 0;
    size = 0;
    return dispatch([out](const char* chunk, unsigned) {
      *out = *chunk;
      return 0;
    });
  }
};

struct Owner {
  Reader& reader;

  int reference_member_guard_ok(char* out) const {
    if (reader.size == 0)
      return 0;
    return reader.dispatch([out](const char* chunk, unsigned) {
      *out = *chunk;
      return 0;
    });
  }
};

// The callback type is a template parameter: each lambda gets its own copy of
// read_with, which calls the lambda directly.
struct View {
  unsigned size;
  const char* data;

  template <class F>
  int read_with(F&& callback) const {
    if (size == 0)
      return callback(nullptr, 0);
    return callback(data, size);
  }

  int FP_template_member_guard_ok(char* out) const {
    if (size == 0)
      return 0;
    return read_with([out](const char* chunk, unsigned) {
      *out = *chunk;
      return 0;
    });
  }

  int template_unguarded_bad(char* out) const {
    return read_with([out](const char* chunk, unsigned) {
      *out = *chunk;
      return 0;
    });
  }
};

int FP_template_parameter_guard_ok(const View& view, char* out) {
  if (view.size == 0)
    return 0;
  return view.read_with([out](const char* chunk, unsigned) {
    *out = *chunk;
    return 0;
  });
}
} // namespace conditional_callback_member
