/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// CONSTANT_ADDRESS_DEREFERENCE on memory-mapped register overlays. A `volatile`-qualified access
// is the language's own statement that the memory is not ordinary program memory, and addressing
// a device by a fixed address is exactly how it is meant to be reached -- so a constant address
// is not evidence of a bug there.
//
// The suppression is scoped to NON-ZERO constants. A null dereference through a volatile pointer
// is a bug like any other and must keep reporting; the controls below pin that.

namespace constant_address_volatile {

struct Regs {
  volatile unsigned ctrl;
  volatile unsigned status;
};

struct Block {
  Regs regs;
  volatile unsigned flag;
};

struct PlainRegs {
  unsigned ctrl;
  unsigned status;
};

// ---------------- the family being fixed: these must be SILENT ----------------

// the reported shape: a struct overlay at a fixed address, volatile fields
unsigned volatile_struct_read_ok() {
  Regs* r = reinterpret_cast<Regs*>(0x60000000u);
  return r->status;
}

void volatile_struct_write_ok() {
  Regs* r = reinterpret_cast<Regs*>(0x60000000u);
  r->ctrl = 1;
}

// the whole addressing chain of a nested register belongs to reaching it
unsigned volatile_nested_read_ok() {
  Block* b = reinterpret_cast<Block*>(0x60000100u);
  return b->regs.status;
}

void volatile_nested_write_ok() {
  Block* b = reinterpret_cast<Block*>(0x60000100u);
  b->regs.ctrl = 1;
}

// a volatile scalar register written through a bare literal
void volatile_scalar_write_ok() {
  *reinterpret_cast<volatile unsigned*>(0x60000008u) = 7;
}

// an array of registers at a fixed address
void volatile_array_write_ok() {
  volatile unsigned* bank = reinterpret_cast<volatile unsigned*>(0x60000200u);
  bank[2] = 3;
}

// Reads. A read converts the lvalue to a value, which drops the qualifier from the expression's
// type, so the access must take `volatile` from the lvalue itself.
unsigned volatile_scalar_read_ok() {
  return *reinterpret_cast<volatile unsigned*>(0x60000004u);
}

unsigned volatile_pointer_read_ok() {
  volatile unsigned* p = reinterpret_cast<volatile unsigned*>(0x60000004u);
  return *p;
}

unsigned volatile_array_read_ok() {
  volatile unsigned* bank = reinterpret_cast<volatile unsigned*>(0x60000200u);
  return bank[2];
}

void volatile_poll_ok() {
  volatile unsigned* p = reinterpret_cast<volatile unsigned*>(0x60000004u);
  while ((*p & 1u) == 0) {
  }
}

unsigned const_volatile_read_ok() {
  return *reinterpret_cast<const volatile unsigned*>(0x60000004u);
}

typedef volatile unsigned reg32_t;

unsigned volatile_typedef_read_ok() { return *reinterpret_cast<reg32_t*>(0x60000004u); }

// a volatile object whose fields are not declared volatile: the qualifier comes from the object
unsigned volatile_object_read_ok() {
  volatile PlainRegs* r = reinterpret_cast<volatile PlainRegs*>(0x60000000u);
  return r->status;
}

void volatile_object_write_ok() {
  volatile PlainRegs* r = reinterpret_cast<volatile PlainRegs*>(0x60000000u);
  r->ctrl = 1;
}

// a postfix increment is a value, not an lvalue, so its type has no qualifier either
void volatile_post_increment_ok() {
  volatile unsigned* p = reinterpret_cast<volatile unsigned*>(0x60000004u);
  (*p)++;
}

unsigned volatile_reference_read_ok() {
  volatile unsigned& reg = *reinterpret_cast<volatile unsigned*>(0x60000004u);
  return reg;
}

// a register reached by an offset from a register base
unsigned volatile_base_plus_offset_read_ok() {
  volatile unsigned* base = reinterpret_cast<volatile unsigned*>(0x60000000u);
  return *(base + 1);
}

// a zero index or offset does not make a register address null: the register access is excused
// and the null dereference after it is reported
int volatile_zero_index_then_null_bad() {
  volatile int* reg = reinterpret_cast<volatile int*>(0x60000000u);
  int index = 0;
  *(reg + index) = 1;
  int* q = nullptr;
  return *q;
}

void volatile_register_from_zero_offset_ok() {
  unsigned long offset = 0;
  volatile int* reg = reinterpret_cast<volatile int*>(0x60000000ul + offset);
  *reg = 1;
}

// ---------------- controls that MUST keep reporting ----------------

// the same overlay WITHOUT volatile: not a register, still reported
unsigned nonvolatile_struct_read_bad() {
  PlainRegs* r = reinterpret_cast<PlainRegs*>(0x60000000u);
  return r->status;
}

void nonvolatile_struct_write_bad() {
  PlainRegs* r = reinterpret_cast<PlainRegs*>(0x60000000u);
  r->ctrl = 1;
}

// the scalar read of the same address WITHOUT volatile
unsigned nonvolatile_scalar_read_bad() {
  unsigned* p = reinterpret_cast<unsigned*>(0x60000004u);
  return *p;
}

// a plain small constant address, no volatile anywhere
int nonvolatile_small_constant_bad() {
  int* p = reinterpret_cast<int*>(4);
  return *p;
}

// THE control for the zero-scoping: a null dereference through a VOLATILE pointer is still a
// null dereference. If this goes silent the suppression has eaten NULLPTR_DEREFERENCE.
unsigned volatile_null_deref_bad() {
  volatile unsigned* p = nullptr;
  return *p;
}

void volatile_null_store_bad() {
  volatile unsigned* p = nullptr;
  *p = 1;
}

// same, through a volatile struct overlay at address 0
unsigned volatile_struct_null_deref_bad() {
  Regs* r = reinterpret_cast<Regs*>(0);
  return r->status;
}

void volatile_struct_null_store_bad() {
  Regs* r = reinterpret_cast<Regs*>(0);
  r->ctrl = 1;
}

// and through a null volatile object
unsigned volatile_object_null_read_bad() {
  volatile PlainRegs* r = nullptr;
  return r->status;
}

// ---------------- an offset from a null volatile pointer ----------------

// An offset from a null volatile pointer is not a register address, but Pulse folds `null + k`
// into the constant `k`, so the access looks like a register access and is excused. These come
// back once Pulse tracks a null origin per pointer value: then flip FN_ to _bad.

// expected silent: null+offset under CONSTANT_ADDRESS; restore after per-pointer provenance
int FN_d1_null_plus_offset_volatile_read() {
  volatile int* p = nullptr;
  return *(p + 1);
}

// expected silent: null+offset under CONSTANT_ADDRESS; restore after per-pointer provenance
int FN_null_plus_one_read_bad() {
  volatile int* p = nullptr;
  return *(p + 1);
}

// expected silent: null+offset under CONSTANT_ADDRESS; restore after per-pointer provenance
int FN_null_plus_one_bad() {
  volatile int* p = nullptr;
  return *(p + 1);
}

// ---------------- the documented, owner-accepted cost of option O1 ----------------

// A volatile write at a tiny address looks like a bug, but with no magnitude gate `volatile`
// alone decides, so this goes silent. The owner accepted that when approving O1, because a
// small literal address is not in fact anomalous on a microcontroller: on Cortex-M, address
// 0x4 is the reset vector, and such registers are reached exactly this way. Gating on
// magnitude -- option O2 -- would keep this report only by bringing those false positives
// back, so the magnitude of the address is not evidence either way and only `volatile` is.
void FN_volatile_small_constant_bad() {
  *reinterpret_cast<volatile int*>(4) = 1;
}

} // namespace constant_address_volatile
