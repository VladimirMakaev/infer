/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace block_template_argument {

// the specialization for a block type whose signature has an enumeration is
// not the one for the type of the values of the enumeration

enum class Byte : unsigned char { Zero };
using EnumBlock = Byte (^)(Byte);
using IntegerBlock = unsigned char (^)(unsigned char);

template <class T>
struct Record;

template <>
struct Record<EnumBlock> {
  int* scalar;
};

template <>
struct Record<IntegerBlock> {
  int* pointer;
};

int read_enum_block_record(const Record<EnumBlock>& record) {
  return *record.scalar;
}

int read_integer_block_record(const Record<IntegerBlock>& record) {
  return *record.pointer;
}

int enum_block_record_null_bad() {
  Record<EnumBlock> record{nullptr};
  return read_enum_block_record(record);
}

int integer_block_record_null_bad() {
  Record<IntegerBlock> record{nullptr};
  return read_integer_block_record(record);
}

int enum_block_record_valid_ok() {
  int x = 1;
  Record<EnumBlock> record{&x};
  return read_enum_block_record(record);
}

int integer_block_record_valid_ok() {
  int x = 1;
  Record<IntegerBlock> record{&x};
  return read_integer_block_record(record);
}

} // namespace block_template_argument
