/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#import <mutex>

[[noreturn]] void nil_receiver_fail();

void nil_receiver_stop() { nil_receiver_fail(); }

__attribute__((objc_root_class))
@interface NilReceiverStopper
@property(nonatomic) int stopped;
- (void)stop;
+ (void)stopAll;
+ (void)forwardStopAll;
@end

@implementation NilReceiverStopper
- (void)stop {
  nil_receiver_fail();
}

+ (void)stopAll {
  nil_receiver_fail();
}

+ (void)forwardStopAll {
  [self stopAll];
}

- (int)stopped {
  nil_receiver_fail();
}

- (void)setStopped:(int)stopped {
}
@end

@interface NilReceiverChild : NilReceiverStopper
+ (void)stopAll;
@end

@implementation NilReceiverChild
+ (void)stopAll {
}
@end

// A message to nil returns without running the method, so the write after a
// message whose method never returns is still reachable.
class NilReceiver {
 public:
  void set_after_stop(bool run, NilReceiverStopper* stopper, int v) {
    if (run) {
      [stopper stop];
      value_ = v;
    }
  }

  void set_locked(bool run, NilReceiverStopper* stopper, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    set_after_stop(run, stopper, v);
  }

  int get_bad() { return value_; }

 private:
  int value_ = 0;
  std::mutex mutex_;
};

// likewise for a property getter
class NilReceiverGetter {
 public:
  void set_after_getter(bool run, NilReceiverStopper* stopper, int v) {
    if (run) {
      (void)stopper.stopped;
      value_ = v;
    }
  }

  void set_locked(bool run, NilReceiverStopper* stopper, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    set_after_getter(run, stopper, v);
  }

  int get_bad() { return value_; }

 private:
  int value_ = 0;
  std::mutex mutex_;
};

// likewise through a function that only sends the message
class NilReceiverWrapper {
 public:
  void stop(NilReceiverStopper* stopper) { [stopper stop]; }

  void set_after_stop(bool run, NilReceiverStopper* stopper, int v) {
    if (run) {
      stop(stopper);
      value_ = v;
    }
  }

  void set_locked(bool run, NilReceiverStopper* stopper, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    set_after_stop(run, stopper, v);
  }

  int get_bad() { return value_; }

 private:
  int value_ = 0;
  std::mutex mutex_;
};

// A message to a class runs the method found at run time, which may have been
// replaced by one that returns.
class ClassReceiver {
 public:
  void set_after_stop_all(bool run, int v) {
    if (run) {
      [NilReceiverStopper stopAll];
      value_ = v;
    }
  }

  void set_locked(bool run, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    set_after_stop_all(run, v);
  }

  int get_bad() { return value_; }

 private:
  int value_ = 0;
  std::mutex mutex_;
};

// Here [self] in the class method is the subclass, whose method returns.
class InheritedClassReceiver {
 public:
  void set_after_forward(bool run, int v) {
    if (run) {
      [NilReceiverChild forwardStopAll];
      value_ = v;
    }
  }

  void set_locked(bool run, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    set_after_forward(run, v);
  }

  int get_bad() { return value_; }

 private:
  int value_ = 0;
  std::mutex mutex_;
};

// control: a function call runs that function, so the write after it is dead
class DirectCall {
 public:
  void set_after_stop(bool run, int v) {
    if (run) {
      nil_receiver_stop();
      value_ = v;
    }
  }

  void set_locked(bool run, int v) {
    std::lock_guard<std::mutex> guard(mutex_);
    set_after_stop(run, v);
  }

  int get_ok() { return value_; }

 private:
  int value_ = 0;
  std::mutex mutex_;
};
