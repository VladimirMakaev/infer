/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <deque>
#include <fcntl.h>
#include <memory>
#include <queue>
#include <stack>
#include <unistd.h>
#include <utility>
#include <variant>
#include <vector>

// A container or a std::variant that outlives the call owns the pointer, the
// descriptor or the smart pointer stored in it: neither it nor what it holds
// leaks. MEMORY_LEAK_CPP is disabled by default, and the first leak found in a
// state ends the search even when it is not reported.

struct FdHolder {
  int fd;
};

struct IgnoreFd {
  explicit IgnoreFd(const int&) {}
};

class Pool {
 public:
  void deque_push_back_holder_ok(const char* path);
  void deque_push_front_holder_ok(const char* path);
  void deque_emplace_back_holder_ok(const char* path);
  void deque_insert_holder_ok(const char* path);
  void queue_push_holder_ok(const char* path);
  void stack_push_holder_ok(const char* path);
  void priority_queue_push_holder_ok(const char* path);
  void deque_push_back_fd_ok(const char* path);
  void queue_push_fd_ok(const char* path);
  void open_then_keep_fd_ok(const char* path);
  void FP_deque_push_back_moved_owner_ok(const char* path);
  void vector_push_back_holder_ok(const char* path);
  void deque_push_back_holder_unheld_fd_bad(const char* path);
  void deque_insert_zero_fds_bad(const char* path);
  void deque_emplace_ignoring_element_bad(const char* path);
  void queue_emplace_ignoring_element_bad(const char* path);
  void keep_fd(int fd);

 private:
  std::deque<FdHolder*> holders_;
  std::deque<std::unique_ptr<FdHolder>> owned_;
  std::queue<FdHolder*> pending_;
  std::stack<FdHolder*> stacked_;
  std::priority_queue<FdHolder*> ranked_;
  std::deque<int> fds_;
  std::queue<int> queued_fds_;
  std::vector<FdHolder*> all_;
  std::deque<IgnoreFd> ignoring_;
  std::queue<IgnoreFd> ignoring_queue_;
};

void Pool::deque_push_back_holder_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  FdHolder* h = new FdHolder();
  h->fd = fd;
  holders_.push_back(h);
}

void Pool::deque_push_front_holder_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  FdHolder* h = new FdHolder();
  h->fd = fd;
  holders_.push_front(h);
}

void Pool::deque_emplace_back_holder_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  FdHolder* h = new FdHolder();
  h->fd = fd;
  holders_.emplace_back(h);
}

void Pool::deque_insert_holder_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  FdHolder* h = new FdHolder();
  h->fd = fd;
  holders_.insert(holders_.begin(), h);
}

void Pool::queue_push_holder_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  FdHolder* h = new FdHolder();
  h->fd = fd;
  pending_.push(h);
}

void Pool::stack_push_holder_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  FdHolder* h = new FdHolder();
  h->fd = fd;
  stacked_.push(h);
}

void Pool::priority_queue_push_holder_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  FdHolder* h = new FdHolder();
  h->fd = fd;
  ranked_.push(h);
}

void Pool::deque_push_back_fd_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  fds_.push_back(fd);
}

void Pool::queue_push_fd_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  queued_fds_.push(fd);
}

void Pool::keep_fd(int fd) { fds_.push_back(fd); }

// the callee hands the descriptor over to the pool
void Pool::open_then_keep_fd_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  keep_fd(fd);
}

// The deque models hand only pointers and integers over to the deque, and the
// moved-from unique_ptr still deletes the holder: the descriptor it holds
// looks leaked.
void Pool::FP_deque_push_back_moved_owner_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  std::unique_ptr<FdHolder> h(new FdHolder());
  h->fd = fd;
  owned_.push_back(std::move(h));
}

void Pool::vector_push_back_holder_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  FdHolder* h = new FdHolder();
  h->fd = fd;
  all_.push_back(h);
}

// the deque keeps the holder, but the second descriptor is held by nothing
void Pool::deque_push_back_holder_unheld_fd_bad(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  FdHolder* h = new FdHolder();
  h->fd = fd;
  holders_.push_back(h);
  int unheld = open(path, O_RDONLY);
  if (unheld == -1) {
    return;
  }
}

// zero copies of the descriptor are inserted
void Pool::deque_insert_zero_fds_bad(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  fds_.insert(fds_.begin(), 0, fd);
}

// the element built from the descriptor does not keep it
void Pool::deque_emplace_ignoring_element_bad(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  ignoring_.emplace_back(fd);
}

void Pool::queue_emplace_ignoring_element_bad(const char* path) {
  const int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  ignoring_queue_.emplace(fd);
}

// a local container dies with the function, and nothing closes the descriptor
void local_deque_of_fds_dropped_bad(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  std::deque<int> local;
  local.push_back(fd);
}

void local_queue_of_fds_dropped_bad(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  std::queue<int> local;
  local.push(fd);
}

struct FdPool {
  std::deque<int> fds;
};

// same when the container is a member of a local object
void local_pool_of_fds_dropped_bad(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  FdPool pool;
  pool.fds.push_back(fd);
}

// The holder is dropped: it leaks, and so does the descriptor it holds, which
// is not reported as the leak of the holder is found first.
void FN_leak_holder_and_fd_bad(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  FdHolder* h = new FdHolder();
  h->fd = fd;
}

// destroying the deque deletes the holder, which never closes its descriptor
void local_deque_of_owners_dropped_bad(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  std::unique_ptr<FdHolder> h(new FdHolder());
  h->fd = fd;
  std::deque<std::unique_ptr<FdHolder>> local;
  local.push_back(std::move(h));
}

struct Encoder {
  int fd;
};

struct OpenError {
  int code;
};

using EncoderOrError = std::variant<std::unique_ptr<Encoder>, OpenError>;

EncoderOrError variant_converting_owner_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return OpenError{fd};
  }
  Encoder* encoder = new Encoder();
  encoder->fd = fd;
  return EncoderOrError(std::unique_ptr<Encoder>(encoder));
}

// a result type over a variant, built in place from its by-value argument
template <typename T>
class Result {
 public:
  Result(T value) : value_(std::in_place_index<0>, std::move(value)) {}
  Result(OpenError error) : value_(std::in_place_index<1>, error) {}

 private:
  std::variant<T, OpenError> value_;
};

Result<std::unique_ptr<Encoder>> variant_in_place_index_owner_ok(
    const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return OpenError{fd};
  }
  std::unique_ptr<Encoder> encoder(new Encoder());
  encoder->fd = fd;
  return encoder;
}

EncoderOrError variant_in_place_type_owner_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return OpenError{fd};
  }
  Encoder* encoder = new Encoder();
  encoder->fd = fd;
  return EncoderOrError(std::in_place_type<std::unique_ptr<Encoder>>, encoder);
}

EncoderOrError variant_from_local_owner_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return OpenError{fd};
  }
  std::unique_ptr<Encoder> encoder(new Encoder());
  encoder->fd = fd;
  return EncoderOrError(std::move(encoder));
}

// the variant deletes the holder when it dies, and the holder never closes its
// descriptor
void local_variant_moved_owner_dropped_bad(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  std::unique_ptr<FdHolder> h(new FdHolder());
  h->fd = fd;
  std::variant<std::unique_ptr<FdHolder>, OpenError> local(std::move(h));
}

// the alternative built from the descriptor does not keep it
std::variant<IgnoreFd, OpenError> variant_ignoring_alternative_bad(
    const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return OpenError{fd};
  }
  return std::variant<IgnoreFd, OpenError>(std::in_place_type<IgnoreFd>, fd);
}

std::unique_ptr<Encoder> unique_ptr_return_ok(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return nullptr;
  }
  std::unique_ptr<Encoder> encoder(new Encoder());
  encoder->fd = fd;
  return encoder;
}

// The encoder is released from its owner and dropped: its descriptor is not
// reported as the leak of the encoder is found first.
void FN_leak_encoder_bad(const char* path) {
  int fd = open(path, O_RDONLY);
  if (fd == -1) {
    return;
  }
  std::unique_ptr<Encoder> encoder(new Encoder());
  encoder->fd = fd;
  encoder.release();
}
