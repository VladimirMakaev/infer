/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#import <mutex>
#import <Foundation/NSObject.h>

@interface Basic : NSObject
- (int)read_bad;
- (void)write_bad:(int)data;
@end

@implementation Basic {
  std::mutex _mutex;
  int _data;
}

- (int)read_bad {
  return _data;
}

- (void)write_bad:(int)data {
  _mutex.lock();
  _data = data;
  _mutex.unlock();
}
@end

// The receiver of an Objective-C method is `self`: a field of self read without
// the lock is still reported, also in a method that fills an out-parameter.
@interface OutParam : NSObject
- (void)copyCount_bad:(int*)out;
- (void)setCount:(int)count;
@end

@implementation OutParam {
  std::mutex _mutex;
  int _count;
}

- (void)copyCount_bad:(int*)out {
  *out = _count;
}

- (void)setCount:(int)count {
  _mutex.lock();
  _count = count;
  _mutex.unlock();
}
@end
