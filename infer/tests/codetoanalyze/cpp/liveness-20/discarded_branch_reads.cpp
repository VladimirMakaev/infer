/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A store is forgiven in an instantiation only when the `if constexpr` branch
// that the instantiation discards certainly reads the stored value: the read
// comes first in the branch, before anything with side effects. Every case but
// the first is a dead store in all its instantiations and must stay reported.

namespace discarded_branch_reads {

extern void consume(int);
template <class... Ts>
void consume_many(Ts...);

// live in <true>
template <bool B>
void read_discarded_ok(int* p) {
  int v = *p;
  if constexpr (B) {
    consume(v);
  }
}
template void read_discarded_ok<false>(int*);
template void read_discarded_ok<true>(int*);

// the branch overwrites `v` before reading it
template <bool B>
void overwritten_before_read_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    v = p[1];
    consume(v);
  }
}
template void overwritten_before_read_bad<false>(int*);
template void overwritten_before_read_bad<true>(int*);

// the read needs both B and !B
template <bool B>
void incompatible_arms_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    if constexpr (!B) {
      consume(v);
    }
  }
}
template void incompatible_arms_bad<false>(int*);
template void incompatible_arms_bad<true>(int*);

// a capture by reference that only writes
template <bool B>
void ref_capture_write_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    [&v, p] { v = p[1]; }();
  }
}
template void ref_capture_write_bad<false>(int*);
template void ref_capture_write_bad<true>(int*);

// a write through the address
template <bool B>
void address_only_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    *(&v) = p[1];
  }
}
template void address_only_bad<false>(int*);
template void address_only_bad<true>(int*);

// the builtin reads no value
template <bool B>
void object_size_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    consume(__builtin_object_size(&v, 0));
  }
}
template void object_size_bad<false>(int*);
template void object_size_bad<true>(int*);

// the pack expands to no read where the branch is taken
template <int... Ns>
void empty_pack_bad(int* p) {
  int v = *p;
  if constexpr (sizeof...(Ns) != 0) {
    consume(0);
  } else {
    consume_many((v + Ns)...);
  }
}
template void empty_pack_bad<>(int*);
template void empty_pack_bad<1>(int*);

// overwritten before the read, in a lambda of the instantiation
template <bool B>
auto nested_lambda_bad(int* p) {
  return [p] {
    int v = *p;
    if constexpr (B) {
      v = p[1];
      consume(v);
    }
  };
}
template auto nested_lambda_bad<false>(int*);
template auto nested_lambda_bad<true>(int*);

// never read
template <bool B>
void true_positive_control_bad(int* p) {
  int w = *p;
  if constexpr (B) {
    w = p[1];
  }
}
template void true_positive_control_bad<false>(int*);
template void true_positive_control_bad<true>(int*);

// the read never runs
template <bool B>
void read_under_false_condition_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    if (false) {
      consume(v);
    }
  }
}
template void read_under_false_condition_bad<false>(int*);

// the loop runs no iteration
template <bool B>
void read_in_zero_trip_loop_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    for (int i = 0; i < 0; i++) {
      consume(v);
    }
  }
}
template void read_in_zero_trip_loop_bad<false>(int*);

// the read comes after a return
template <bool B>
void read_after_return_bad(int* p) {
  int v = *p;
  if constexpr (B) {
    return;
    consume(v);
  }
}
template void read_after_return_bad<false>(int*);

// the `if constexpr` itself never runs
template <bool B>
void discarded_branch_under_false_condition_bad(int* p) {
  int v = *p;
  if (false) {
    if constexpr (B) {
      consume(v);
    }
  }
}
template void discarded_branch_under_false_condition_bad<false>(int*);

} // namespace discarded_branch_reads
