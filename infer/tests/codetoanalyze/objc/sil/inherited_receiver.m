/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Messages to inherited methods that this file only declares. The Textual
// declaration of such a method has the method's own class as its receiver,
// whatever the class of the receiver of its last call.

@interface Animal
- (void)run:(int)x;
- (void)hop;
@end

@interface Bird : Animal
@end

@interface Chick : Bird
@end

@interface Other
- (void)ping;
@end

@implementation Animal

// a message to the method on its own class
- (void)ownClass_ok {
  [self run:1];
}

@end

@implementation Bird

// a message to an inherited method on a subclass, the last call of -run:
- (void)inheritedOnSubclass_bad {
  [self run:2];
}

// a null dereference after a message to an inherited method, reported on the
// native capture and on its round trip alike
- (int)nullDerefAfterInheritedCall_bad {
  int* p = 0;
  [self hop];
  return *p;
}

@end

@implementation Chick

// a message to an inherited method on a subclass of a subclass, the last call
// of -hop
- (void)inheritedOnSubSubclass_bad {
  [self hop];
}

@end

@implementation Other

// a message to the method of a class without superclass
- (void)noSuperclass_ok {
  [self ping];
}

@end
