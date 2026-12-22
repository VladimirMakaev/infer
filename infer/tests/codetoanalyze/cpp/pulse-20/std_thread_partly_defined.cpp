/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A std::thread whose library is only partly translated: its move assignment and swap have no
// body, as if defined in another translation unit, while joinable() reads the library's own field.
// No other file of this suite includes <thread> or defines std::thread.

namespace std {

class thread {
 public:
  thread() noexcept : running(false) {}
  explicit thread(void (*)()) noexcept : running(true) {}
  thread& operator=(thread&& other) noexcept;
  void swap(thread& other) noexcept;
  bool joinable() const noexcept { return running; }

 private:
  bool running;
};

} // namespace std

namespace std_thread_partly_defined {

void work() {}

int started_joinable_bad() {
  std::thread src(work);
  if (src.joinable()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int swapped_in_unknown_swap_bad() {
  std::thread dst;
  std::thread src(work);
  dst.swap(src);
  if (dst.joinable()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int moved_in_unknown_move_assignment_bad() {
  std::thread dst;
  std::thread src(work);
  dst = static_cast<std::thread&&>(src);
  if (dst.joinable()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int default_not_joinable_ok() {
  std::thread dst;
  if (dst.joinable()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace std_thread_partly_defined
