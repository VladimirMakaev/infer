/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Taint through libc++'s std::type_index, whose constructors and name() get no
// body here: the unknown constructor passes the taint of its argument to the
// index, and approving the index leaves the type_info it was built from as it
// was.
#include <typeindex>
#include <typeinfo>

extern void* __infer_taint_source();
extern void __infer_taint_sink(const char* name);
extern void __infer_taint_sink(const std::type_info& type);

namespace type_index_taint {

const std::type_info& tainted_type() {
  return *static_cast<const std::type_info*>(__infer_taint_source());
}

void approve_index(const std::type_index& index) {}

void name_of_tainted_type_bad() {
  std::type_index index(tainted_type());
  __infer_taint_sink(index.name());
}

void name_of_untainted_type_ok() {
  std::type_index index(typeid(int));
  __infer_taint_sink(index.name());
}

void tainted_type_direct_bad() { __infer_taint_sink(tainted_type()); }

void type_after_index_approved_bad() {
  const std::type_info& type = tainted_type();
  std::type_index index(type);
  approve_index(index);
  __infer_taint_sink(type);
}

} // namespace type_index_taint
