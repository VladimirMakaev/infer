/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Enough races that the RacerD issues of this file do not fit under the limit this test runs with,
// while each of its procedures does. Storing them used to abort the analysis; they are dropped
// instead, and the Pulse issue of this file is still reported.

namespace std {
class mutex {
 public:
  void lock();
  void unlock();
};
} // namespace std

#define NAME(n) field_with_a_name_long_enough_to_make_every_issue_about_it_big_##n
#define FIELD(n) int NAME(n);
#define WRITE(n) NAME(n) = 1;
// races that are found but dropped, with all the issues of this file
#define READ(n) \
  int FN_read_##n##_bad() { return NAME(n); }
#define TEN(M, n) \
  M(n##0)         \
  M(n##1)         \
  M(n##2)         \
  M(n##3)         \
  M(n##4)         \
  M(n##5)         \
  M(n##6)         \
  M(n##7)         \
  M(n##8)         \
  M(n##9)
#define HUNDRED(M) \
  TEN(M, 1)        \
  TEN(M, 2)        \
  TEN(M, 3)        \
  TEN(M, 4)        \
  TEN(M, 5)        \
  TEN(M, 6)        \
  TEN(M, 7)        \
  TEN(M, 8)        \
  TEN(M, 9)        \
  TEN(M, 10)

class ManyRaces {
 public:
  void write_all() {
    mutex_.lock();
    HUNDRED(WRITE)
    mutex_.unlock();
  }

  HUNDRED(READ)

 private:
  std::mutex mutex_;
  HUNDRED(FIELD)
};

void null_dereference_bad() {
  int* p = nullptr;
  *p = 42;
}
