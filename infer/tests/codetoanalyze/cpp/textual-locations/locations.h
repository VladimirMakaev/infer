// Copyright (c) Facebook, Inc. and its affiliates.
//
// This source code is licensed under the MIT license found in the
// LICENSE file in the root directory of this source tree.

// Code defined in a header is reported in the header, also after the round trip.

inline int deref_null_in_header_bad() {
  int* p = nullptr;
  return *p;
}
