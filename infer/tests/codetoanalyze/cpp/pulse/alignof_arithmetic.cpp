/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <cstring>

// `alignof(T)` is a compile-time constant, and the frontend translates it as one. If it were an
// unknown instead, `round_up` below would divide by an unknown, which cannot be folded: the
// rounded value of an already-aligned pointer would not be known equal to that pointer, so the
// `padding != 0` guard would stay satisfiable and the fill would be explored on a null range.

namespace alignof_arithmetic {

std::size_t round_up(std::size_t n, std::size_t align) {
  return ((n + align - 1) / align) * align;
}

// The other half of the same idiom. For a power-of-two alignment the two agree, and real code
// uses this one wherever the division is thought too expensive. `~(align - 1)` is a mask of
// every bit above the alignment, which as a std::size_t is a value no signed 64-bit integer can
// hold -- that is the difference from `round_up`, and it is what the cases at the bottom of
// this file are about.
std::size_t round_up_mask(std::size_t n, std::size_t align) {
  return (n + align - 1) & ~(align - 1);
}

struct Padded {
  char c;
  int i;
}; // alignof 4, sizeof 8: a type whose alignment is NOT its size

struct alignas(32) OverAligned {
  char c;
}; // alignment larger than any member needs

// An empty range: begin is null, so round_up leaves it alone and the fill is unreachable.
void fill_float(void* begin) {
  std::size_t aligned =
      round_up(reinterpret_cast<std::size_t>(begin), alignof(float));
  std::ptrdiff_t padding =
      reinterpret_cast<char*>(aligned) - static_cast<char*>(begin);
  if (padding != 0) {
    memset(begin, 0, padding);
  }
}

void empty_float_range_ok() { fill_float(nullptr); }

// The same, for a type whose alignment differs from its size. Folding `alignof` to the SIZE
// would put 8 here instead of 4 and still be silent, so this case alone does not pin the
// difference -- `padded_offset_by_align_bad` below is what does.
void fill_padded(void* begin) {
  std::size_t aligned =
      round_up(reinterpret_cast<std::size_t>(begin), alignof(Padded));
  std::ptrdiff_t padding =
      reinterpret_cast<char*>(aligned) - static_cast<char*>(begin);
  if (padding != 0) {
    memset(begin, 0, padding);
  }
}

void empty_padded_range_ok() { fill_padded(nullptr); }

void fill_over_aligned(void* begin) {
  std::size_t aligned =
      round_up(reinterpret_cast<std::size_t>(begin), alignof(OverAligned));
  std::ptrdiff_t padding =
      reinterpret_cast<char*>(aligned) - static_cast<char*>(begin);
  if (padding != 0) {
    memset(begin, 0, padding);
  }
}

void empty_over_aligned_range_ok() { fill_over_aligned(nullptr); }

void fill_pointer(void* begin) {
  std::size_t aligned =
      round_up(reinterpret_cast<std::size_t>(begin), alignof(void*));
  std::ptrdiff_t padding =
      reinterpret_cast<char*>(aligned) - static_cast<char*>(begin);
  if (padding != 0) {
    memset(begin, 0, padding);
  }
}

void empty_pointer_range_ok() { fill_pointer(nullptr); }

// TRUE POSITIVE. The offset is the alignment itself, so the guard is true and the null range is
// really written. Must keep reporting: the change makes `alignof` known, and a known value
// decides this branch the other way.
void fill_offset_by_align(void* begin) {
  std::size_t moved = reinterpret_cast<std::size_t>(begin) + alignof(float);
  std::ptrdiff_t padding =
      reinterpret_cast<char*>(moved) - static_cast<char*>(begin);
  if (padding != 0) {
    memset(begin, 0, padding);
  }
}

void offset_by_align_bad() { fill_offset_by_align(nullptr); }

// TRUE POSITIVE, and the one case that tells a folded ALIGNMENT from a folded SIZE: for Padded
// the alignment is 4 and the size is 8, so this writes only when the value really is 4.
void fill_when_align_is_four(void* begin) {
  if (alignof(Padded) == 4) {
    memset(begin, 0, 1);
  }
}

void padded_offset_by_align_bad() { fill_when_align_is_four(nullptr); }

// The mirror of the above: unreachable, because the alignment of Padded is not its size. An
// implementation that folded `alignof` to `sizeof` would report here.
void fill_when_align_is_eight(void* begin) {
  if (alignof(Padded) == 8) {
    memset(begin, 0, 1);
  }
}

void padded_not_size_ok() { fill_when_align_is_eight(nullptr); }

// `__alignof__` is the GNU spelling, which clang reports as a preferred alignment.
void fill_when_preferred_align_is_four(void* begin) {
  if (__alignof__(Padded) == 4) {
    memset(begin, 0, 1);
  }
}

void preferred_align_bad() { fill_when_preferred_align_is_four(nullptr); }

// The GNU spelling on the silent side. The case above reports whether or not the preferred
// alignment is known -- an unknown can be four -- so it is this one that needs the value: an
// unknown divisor leaves the rounded pointer unconstrained and the fill is explored again.
void fill_preferred(void* begin) {
  std::size_t aligned =
      round_up(reinterpret_cast<std::size_t>(begin), __alignof__(Padded));
  std::ptrdiff_t padding =
      reinterpret_cast<char*>(aligned) - static_cast<char*>(begin);
  if (padding != 0) {
    memset(begin, 0, padding);
  }
}

void empty_preferred_range_ok() { fill_preferred(nullptr); }

// --- the mask form ----------------------------------------------------------------------
//
// Rounding up with a mask gives the same answer as `round_up` for a power-of-two alignment,
// but it goes through a value that does not fit a signed 64-bit integer, so the analyser may
// not be able to compute it. Not being able to compute a value is fine. Replacing it with a
// value that is wrong is not: the cases below fix what "cannot compute" is allowed to mean.
//
// MEASURED, so that nobody reads more into these than they say: the two cases written as
// `~(align - 1)` are silent whether or not the fix below is in. `~(4 - 1)` is held as the
// signed -4, which is representable, so they never reach the fold that was at fault. They are
// kept because that spelling is the one real code writes, but their silence is not evidence.
// `wide_mask_truthy_ok` is the case with the power: it is the one that reported before.

// The mask leaves a null begin at zero -- (0 + 3) & ~3 == 0 -- so the padding is zero and the
// fill is unreachable. A rounded value of anything else makes the padding non-zero and writes
// through a null pointer.
void fill_float_mask(void* begin) {
  std::size_t aligned =
      round_up_mask(reinterpret_cast<std::size_t>(begin), alignof(float));
  std::ptrdiff_t padding =
      reinterpret_cast<char*>(aligned) - static_cast<char*>(begin);
  if (padding != 0) {
    memset(begin, 0, padding);
  }
}

void empty_float_range_mask_ok() { fill_float_mask(nullptr); }

// A bare truthiness test on the rounded value. `if (aligned)` says the value is not zero; it
// does not say the value is one. With a null begin the rounded value is (0 + 8 + 3) & ~3 == 8,
// so the `!= 1` test holds and the function returns before the fill.
void fill_when_aligned_is_truthy(void* begin) {
  std::size_t aligned =
      round_up_mask(reinterpret_cast<std::size_t>(begin) + 8, alignof(float));
  if (aligned) {
    if (aligned != 1) {
      return;
    }
    memset(begin, 0, 1);
  }
}

void aligned_truthy_not_one_ok() { fill_when_aligned_is_truthy(nullptr); }

// TRUE POSITIVE, and the control in the other direction: the mask really does leave a null
// begin at zero, so this fill is reached and must keep reporting. An analyser that rounded the
// value to anything but zero would go silent here, so the two cases above cannot be satisfied
// by giving up on the expression altogether.
void fill_mask_of_null(void* begin) {
  std::size_t aligned =
      round_up_mask(reinterpret_cast<std::size_t>(begin), alignof(float));
  if (aligned == 0) {
    memset(begin, 0, 1);
  }
}

void mask_of_null_bad() { fill_mask_of_null(nullptr); }

// The same truthiness shape with the mask written out, so that it cannot be held as a small
// negative number instead. If the case above is silent and this one is not, the difference is
// the width of the mask and not the shape of the expression.
void fill_with_wide_mask(void* begin) {
  std::size_t aligned =
      (reinterpret_cast<std::size_t>(begin) + 3) & 0xFFFFFFFFFFFFFFFCull;
  if (aligned) {
    if (aligned != 1) {
      return;
    }
    memset(begin, 0, 1);
  }
}

void wide_mask_truthy_ok() { fill_with_wide_mask(nullptr); }

} // namespace alignof_arithmetic
