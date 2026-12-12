/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// CONSTANT_ADDRESS_DEREFERENCE on memory-mapped registers in C, see also
// cpp/pulse/constant_address_volatile.cpp. In C, the assignment, the compound assignment and the
// increment of a volatile lvalue all have the unqualified type of that lvalue, and so does its
// value when it is read, and a struct copy accesses the members with their declared types, so
// every access must take `volatile` from the lvalue itself.

typedef struct {
  unsigned int data;
  unsigned int status;
} cav_uart_t;

typedef struct {
  volatile unsigned int data;
  volatile unsigned int status;
} cav_vuart_t;

typedef volatile unsigned int cav_reg32_t;

// a block whose only member is a register block declared volatile, and the same without volatile
typedef struct {
  volatile cav_uart_t ports;
} cav_block_t;

typedef struct {
  cav_uart_t ports;
} cav_plain_block_t;

#define CAV_REG (*(volatile unsigned int*)0x40000000u)
#define CAV_TREG (*(cav_reg32_t*)0x40000004u)
#define CAV_UART ((volatile cav_uart_t*)0x40001000u)
#define CAV_VUART ((cav_vuart_t*)0x40002000u)

// ---------------- registers: these must be SILENT ----------------

unsigned int volatile_register_read_ok(void) { return CAV_REG; }

void volatile_register_write_ok(void) { CAV_REG = 1u; }

void volatile_register_set_bit_ok(void) { CAV_REG |= 2u; }

void volatile_register_increment_ok(void) { ++CAV_REG; }

void volatile_register_post_decrement_ok(void) { CAV_REG--; }

unsigned int volatile_typedef_register_read_ok(void) { return CAV_TREG; }

void volatile_typedef_register_write_ok(void) { CAV_TREG = 3u; }

// a volatile object whose fields are not declared volatile
unsigned int volatile_object_read_ok(void) { return CAV_UART->data; }

void volatile_object_write_ok(void) { CAV_UART->data = 0x41u; }

void volatile_object_poll_ok(void) {
  while ((CAV_UART->status & 1u) == 0u) {
  }
}

// fields declared volatile
unsigned int volatile_field_read_ok(void) { return CAV_VUART->data; }

void volatile_field_write_ok(void) { CAV_VUART->data = 0x41u; }

unsigned int volatile_pointer_read_ok(void) {
  volatile unsigned int* p = (volatile unsigned int*)0x40000018u;
  return *p;
}

void volatile_pointer_write_ok(void) {
  volatile unsigned int* p = (volatile unsigned int*)0x40000018u;
  *p = 5u;
}

// a register reached by an offset from a register base
unsigned int volatile_base_plus_offset_read_ok(void) {
  volatile unsigned int* base = (volatile unsigned int*)0x40000000u;
  return *(base + 1);
}

void volatile_base_plus_offset_write_ok(void) {
  volatile unsigned int* base = (volatile unsigned int*)0x40000000u;
  *(base + 1) = 1u;
}

// a zero index or offset does not make a register address null: the register access is excused
// and the null dereference after it is reported
int volatile_zero_index_then_null_bad(void) {
  volatile unsigned int* reg = (volatile unsigned int*)0x40000000u;
  int index = 0;
  *(reg + index) = 1u;
  int* q = 0;
  return *q;
}

void volatile_register_from_zero_offset_ok(void) {
  unsigned long offset = 0;
  volatile unsigned int* reg = (volatile unsigned int*)(0x40000000ul + offset);
  *reg = 1u;
}

// the value of an assignment reads the register again
unsigned int volatile_object_assign_result_ok(void) { return CAV_UART->data = 1u; }

unsigned int volatile_object_compound_result_ok(void) { return CAV_UART->data += 1u; }

// whole-struct copies out of and into a register block
void volatile_struct_copy_from_ok(cav_uart_t* out) { *out = *CAV_UART; }

void volatile_struct_copy_to_ok(const cav_uart_t* in) { *CAV_UART = *in; }

unsigned int volatile_struct_init_ok(void) {
  cav_uart_t snapshot = *CAV_UART;
  return snapshot.status;
}

cav_uart_t volatile_struct_return_ok(void) { return *CAV_UART; }

// a member declared volatile makes its own members volatile in a copy
void volatile_member_struct_copy_ok(cav_block_t* out) { *out = *(cav_block_t*)0x40004000u; }

// ---------------- controls that MUST keep reporting ----------------

unsigned int nonvolatile_register_read_bad(void) {
  return *(unsigned int*)0x40000000u;
}

void nonvolatile_register_write_bad(void) { *(unsigned int*)0x40000000u = 1u; }

unsigned int nonvolatile_object_read_bad(void) {
  cav_uart_t* u = (cav_uart_t*)0x40001000u;
  return u->data;
}

int nonvolatile_small_constant_bad(void) {
  int* p = (int*)4;
  return *p;
}

unsigned int nonvolatile_object_assign_result_bad(void) {
  return ((cav_uart_t*)0x40001000u)->data = 1u;
}

// a copy between a register block and plain memory at a fixed address: only the register side is
// excused, so the plain side still reports, in both directions
void struct_copy_register_to_plain_bad(void) { *(cav_uart_t*)0x40003000u = *CAV_UART; }

void struct_copy_plain_to_register_bad(void) { *CAV_UART = *(cav_uart_t*)0x40003000u; }

unsigned int nonvolatile_struct_init_bad(void) {
  cav_uart_t snapshot = *(cav_uart_t*)0x40003000u;
  return snapshot.status;
}

cav_uart_t nonvolatile_struct_return_bad(void) { return *(cav_uart_t*)0x40003000u; }

void nonvolatile_member_struct_copy_bad(cav_plain_block_t* out) {
  *out = *(cav_plain_block_t*)0x40004000u;
}

// a null dereference through a volatile pointer is still a null dereference
unsigned int volatile_null_read_bad(void) {
  volatile unsigned int* p = 0;
  return *p;
}

void volatile_null_write_bad(void) {
  volatile unsigned int* p = 0;
  *p = 1u;
}

unsigned int volatile_object_null_read_bad(void) {
  volatile cav_uart_t* u = 0;
  return u->data;
}

// ---------------- an offset from a null volatile pointer ----------------

// An offset from a null volatile pointer is not a register address, but Pulse folds `null + k`
// into the constant `k`, so the access looks like a register access and is excused. These come
// back once Pulse tracks a null origin per pointer value: then flip FN_ to _bad.

// expected silent: null+offset under CONSTANT_ADDRESS; restore after per-pointer provenance
int FN_d1_null_plus_offset_volatile_read(void) {
  volatile int* p = 0;
  return *(p + 1);
}

// expected silent: null+offset under CONSTANT_ADDRESS; restore after per-pointer provenance
void FN_d2_null_plus_offset_volatile_write(void) {
  volatile int* p = 0;
  *(p + 1) = 1;
}

// expected silent: null+offset under CONSTANT_ADDRESS; restore after per-pointer provenance
int FN_null_chain_read_bad(void) {
  volatile int* p = 0;
  volatile int* q = p + 2;
  return *(q - 1);
}

// expected silent: null+offset under CONSTANT_ADDRESS; restore after per-pointer provenance
int FN_null_plus_one_read_bad(void) {
  volatile int* p = 0;
  return *(p + 1);
}

// expected silent: null+offset under CONSTANT_ADDRESS; restore after per-pointer provenance
void FN_null_plus_one_write_bad(void) {
  volatile int* p = 0;
  *(p + 1) = 1;
}

// expected silent: null+offset under CONSTANT_ADDRESS; restore after per-pointer provenance
int FN_null_plus_one_bad(void) {
  volatile int* p = 0;
  return *(p + 1);
}

// expected silent: null+offset under CONSTANT_ADDRESS; restore after per-pointer provenance
int FN_d8_char_arith_null_offset_bad(void) {
  volatile char* p = 0;
  return *(volatile int*)(p + 4);
}

// expected silent: null+offset under CONSTANT_ADDRESS; restore after per-pointer provenance
void FN_d11_param_checked_null_offset_bad(volatile int* p) {
  if (p == 0) {
    *(p + 1) = 1;
  }
}

// expected silent: null+offset under CONSTANT_ADDRESS; restore after per-pointer provenance
int FN_d12_maybe_null_offset_bad(int c) {
  volatile int* p = c ? 0 : (volatile int*)0x40000000u;
  return *(p + 1);
}

// ---------------- a register at a tiny address ----------------

// With no magnitude gate, `volatile` alone decides, so a volatile access at a tiny address is
// silent too, as FN_volatile_small_constant_bad is in the C++ test: on a microcontroller such an
// address is a register like any other, and the magnitude of the address is no evidence either way.
void volatile_small_constant_ok(void) { *(volatile int*)4 = 1; }
