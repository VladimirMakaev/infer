/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

void log_name(const char* name);

void func_name() { log_name(__func__); }

void function_macro_name() { log_name(__FUNCTION__); }

void pretty_function_name() { log_name(__PRETTY_FUNCTION__); }
