/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Methods with a __weak class pointer parameter. Their procnames have no class
// for that parameter (Procname.Parameter.of_typ takes the class of a plain
// pointer only), and the Textual round trip keeps them.

@interface Item
@end

@interface Holder
- (void)declaredWeakParam_bad:(__weak Item*)item;
@end

@implementation Holder

// an instance method with a __weak parameter
- (void)weakParam_bad:(__weak Item*)item {
}

// a class method with a __weak parameter
+ (void)classWeakParam_bad:(__weak Item*)item {
}

// a call of a declared method with a __weak parameter
- (void)callDeclaredWeakParam_bad:(Item*)item {
  [self declaredWeakParam_bad:item];
}

// a plain class pointer parameter, which the procname names
- (void)strongParam_ok:(Item*)item {
}

// a null dereference in a method with a __weak parameter, reported on the
// native capture and on its round trip alike
- (int)nullDerefWeakParam_bad:(__weak Item*)item {
  int* p = 0;
  return *p;
}

@end
