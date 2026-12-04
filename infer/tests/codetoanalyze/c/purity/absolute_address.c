/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A store through an address no variable names, as to a memory-mapped
// register, may write memory that outlives the function: it is not side-effect
// free.

#include <stdint.h>

#define REG32(addr) (*(volatile unsigned int*)(addr))
#define BASE 0x40100000u

struct registers {
  unsigned int control;
  unsigned int status;
};

void write_negated_bad(unsigned int v) { REG32(-0x1000L) = v; }

void set_bits_complemented_bad(unsigned int mask) { REG32(~0xfffUL) |= mask; }

void code_address(void);

void write_function_address_bad(void) { REG32(code_address) = 0u; }

// The destination is computed from a parameter and may be the caller's memory.
void write_encoded_bad(uintptr_t encoded, int value) {
  *(int*)~encoded = value;
}

// A literal address, a constant sum and a field of a register block each get a
// temporary that stands for the address, and a write to a temporary is local.
void FP_write_literal_bad(unsigned int v) { REG32(0x40103000u) = v; }

void FP_write_offset_bad(unsigned int v) { REG32(BASE + 0x2004u) = v; }

void FP_write_field_bad(unsigned int v) {
  ((volatile struct registers*)BASE)->control = v;
}

// The narrowing cast between the complements drops the upper half of the
// address, which may then be any memory.
void write_narrowed_bad(uint64_t tagged, int value) {
  *(int*)(uintptr_t)~(uint32_t)~tagged = value;
}

// Complementing the address of value twice names value only if no cast in
// between narrows it, so the store counts as a side effect, here and in the
// caller.
void FN_write_local_double_complement_ok(void) {
  int value = 0;
  *(int*)~(~(uintptr_t)&value) = 1;
}

void FN_call_write_local_double_complement_ok(void) {
  FN_write_local_double_complement_ok();
}

// The destination is the local when all_ones is ~0, but the address does not
// simplify to it, so the store counts as a side effect.
int FN_write_local_through_unresolved_address_ok(int input,
                                                 uintptr_t all_ones) {
  int local = input;
  *(int*)~((uintptr_t)&local ^ all_ones) = input + 1;
  return local;
}

// Controls, so that the file is not silent for the wrong reason: a store to a
// local and arithmetic over constants are still side-effect free.
int local_store_ok(int input) {
  int local = input;
  local += 1;
  return local;
}

unsigned int masked_ok(unsigned int v) { return v & ~0xfffu; }
