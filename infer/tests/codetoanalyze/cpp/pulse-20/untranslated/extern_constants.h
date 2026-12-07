/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// This header is not translated, see --skip-translation-headers in the
// Makefile. The constants have one definition, in
// untranslated_extern_definition.cpp.
namespace untranslated_extern {

enum class mode : int { first = 7, second = 9 };

extern const mode value;

// defined in extern_private_definition.h, a translated header
extern const mode private_value;

struct holder {
  static const mode member;
};

extern const int int_value;

} // namespace untranslated_extern
