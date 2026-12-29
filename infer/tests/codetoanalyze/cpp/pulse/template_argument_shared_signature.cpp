/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace template_argument_shared_signature {

// the type of the template argument of Record repeats one type twice at every
// level: its name is computed once per distinct type, not once per path

template <int N>
struct Layer {
  using Child = typename Layer<N - 1>::Type;
  using Type = void (*)(Child, Child);
};

template <>
struct Layer<0> {
  using Type = int;
};

template <class>
struct Record {
  int* value;
};

int read_record(const Record<Layer<20>::Type>& record) { return *record.value; }

int null_record_bad() {
  Record<Layer<20>::Type> record{nullptr};
  return read_record(record);
}

int valid_record_ok() {
  int x = 0;
  Record<Layer<20>::Type> record{&x};
  return read_record(record);
}

} // namespace template_argument_shared_signature
