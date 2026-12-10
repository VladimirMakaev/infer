/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

import android.os.Handler;
import android.os.HandlerThread;
import android.os.Message;
import java.util.concurrent.Callable;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;

// Each shape below takes the class locks of its own two classes in opposite orders. Where every
// execution of both orders is a task of one single-thread executor, they never overlap.

// Both orders reach the executor in a static final field through a wrapper that submits its
// argument.
class SerialWrapperA {
  static void aThenBOk() {
    synchronized (SerialWrapperA.class) {
      SerialWrapperB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialWrapperA.class) {
    }
  }
}

class SerialWrapperB {
  static void bThenAOk() {
    synchronized (SerialWrapperB.class) {
      SerialWrapperA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialWrapperB.class) {
    }
  }
}

class SerialWrapper {
  private static final ExecutorService serial = Executors.newSingleThreadExecutor();

  void runSerially(Runnable task) {
    serial.execute(task);
  }

  void first() {
    runSerially(() -> SerialWrapperA.aThenBOk());
  }

  void second() {
    runSerially(() -> SerialWrapperB.bThenAOk());
  }
}

// The wrapper submits a task that captures its argument and calls it.
class SerialCaptureA {
  static void aThenBOk() {
    synchronized (SerialCaptureA.class) {
      SerialCaptureB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialCaptureA.class) {
    }
  }
}

class SerialCaptureB {
  static void bThenAOk() {
    synchronized (SerialCaptureB.class) {
      SerialCaptureA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialCaptureB.class) {
    }
  }
}

class SerialCapture {
  private static final ExecutorService serial = Executors.newSingleThreadExecutor();

  static <T> Future<T> runSerially(Callable<T> work) {
    return serial.submit(
        () -> {
          try {
            return work.call();
          } finally {
            cleanup();
          }
        });
  }

  static void cleanup() {}

  void first() {
    runSerially(
        () -> {
          SerialCaptureA.aThenBOk();
          return null;
        });
  }

  Object second() throws Exception {
    return runSerially(
            () -> {
              SerialCaptureB.bThenAOk();
              return null;
            })
        .get();
  }
}

// A final instance field of a lazily created singleton: one executor, but only instance fields of
// a class proven to be created once could be recognised, and that proof is not attempted.
class SerialSingletonA {
  static void FP_aThenBOk() {
    synchronized (SerialSingletonA.class) {
      SerialSingletonB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialSingletonA.class) {
    }
  }
}

class SerialSingletonB {
  static void FP_bThenAOk() {
    synchronized (SerialSingletonB.class) {
      SerialSingletonA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialSingletonB.class) {
    }
  }
}

class SerialSingleton {
  private static SerialSingleton sole;
  private final ExecutorService serial = Executors.newSingleThreadExecutor();

  private SerialSingleton() {}

  static synchronized SerialSingleton get() {
    if (sole == null) {
      sole = new SerialSingleton();
    }
    return sole;
  }

  void first() {
    serial.execute(() -> SerialSingletonA.FP_aThenBOk());
  }

  void second() {
    serial.execute(() -> SerialSingletonB.FP_bThenAOk());
  }
}

// One order runs on a pool.
class SerialPoolA {
  static void aThenBBad() {
    synchronized (SerialPoolA.class) {
      SerialPoolB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialPoolA.class) {
    }
  }
}

class SerialPoolB {
  static void bThenABad() {
    synchronized (SerialPoolB.class) {
      SerialPoolA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialPoolB.class) {
    }
  }
}

class SerialPool {
  private static final ExecutorService serial = Executors.newSingleThreadExecutor();
  private static final ExecutorService pool = Executors.newFixedThreadPool(4);

  void first() {
    serial.execute(() -> SerialPoolA.aThenBBad());
  }

  void second() {
    pool.execute(() -> SerialPoolB.bThenABad());
  }
}

// One order runs on a thread of its own.
class SerialThreadA {
  static void aThenBBad() {
    synchronized (SerialThreadA.class) {
      SerialThreadB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialThreadA.class) {
    }
  }
}

class SerialThreadB {
  static void bThenABad() {
    synchronized (SerialThreadB.class) {
      SerialThreadA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialThreadB.class) {
    }
  }
}

class SerialThread {
  private static final ExecutorService serial = Executors.newSingleThreadExecutor();

  void first() {
    serial.execute(() -> SerialThreadA.aThenBBad());
  }

  void second() {
    new Thread(() -> SerialThreadB.bThenABad()).start();
  }
}

// Each order runs on its own single-thread executor.
class SerialTwoA {
  static void aThenBBad() {
    synchronized (SerialTwoA.class) {
      SerialTwoB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialTwoA.class) {
    }
  }
}

class SerialTwoB {
  static void bThenABad() {
    synchronized (SerialTwoB.class) {
      SerialTwoA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialTwoB.class) {
    }
  }
}

class SerialTwo {
  private static final ExecutorService one = Executors.newSingleThreadExecutor();
  private static final ExecutorService two = Executors.newSingleThreadExecutor();

  void first() {
    one.execute(() -> SerialTwoA.aThenBBad());
  }

  void second() {
    two.execute(() -> SerialTwoB.bThenABad());
  }
}

// Both orders are tasks of one executor, but the first is also called from an entry point.
class SerialMixedA {
  static void aThenBBad() {
    synchronized (SerialMixedA.class) {
      SerialMixedB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialMixedA.class) {
    }
  }
}

class SerialMixedB {
  static void bThenABad() {
    synchronized (SerialMixedB.class) {
      SerialMixedA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialMixedB.class) {
    }
  }
}

class SerialMixed {
  private static final ExecutorService serial = Executors.newSingleThreadExecutor();

  void first() {
    serial.execute(() -> SerialMixedA.aThenBBad());
  }

  void second() {
    serial.execute(() -> SerialMixedB.bThenABad());
  }

  void direct() {
    SerialMixedA.aThenBBad();
  }
}

// A final instance field of a class anyone can instantiate: two objects run two threads.
class SerialInstanceA {
  static void aThenBBad() {
    synchronized (SerialInstanceA.class) {
      SerialInstanceB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialInstanceA.class) {
    }
  }
}

class SerialInstanceB {
  static void bThenABad() {
    synchronized (SerialInstanceB.class) {
      SerialInstanceA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialInstanceB.class) {
    }
  }
}

class SerialInstance {
  private final ExecutorService serial = Executors.newSingleThreadExecutor();

  void first() {
    serial.execute(() -> SerialInstanceA.aThenBBad());
  }

  void second() {
    serial.execute(() -> SerialInstanceB.bThenABad());
  }

  static void twoObjects() {
    new SerialInstance().first();
    new SerialInstance().second();
  }
}

// The field is not final, so it may hold another executor by the time the second task is
// submitted.
class SerialNotFinalA {
  static void aThenBBad() {
    synchronized (SerialNotFinalA.class) {
      SerialNotFinalB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialNotFinalA.class) {
    }
  }
}

class SerialNotFinalB {
  static void bThenABad() {
    synchronized (SerialNotFinalB.class) {
      SerialNotFinalA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialNotFinalB.class) {
    }
  }
}

class SerialNotFinal {
  private static ExecutorService serial = Executors.newSingleThreadExecutor();

  void first() {
    serial.execute(() -> SerialNotFinalA.aThenBBad());
  }

  void second() {
    serial.execute(() -> SerialNotFinalB.bThenABad());
  }

  static void replace() {
    serial = Executors.newSingleThreadExecutor();
  }
}

// Both orders only run in handleMessage of one handler on one looper thread, but which looper a
// handler has is not tracked.
class SerialLooperRegistry {
  private final Object alpha = new Object();
  private final Object beta = new Object();

  public void FP_alphaThenBetaOk() {
    synchronized (alpha) {
      synchronized (beta) {
      }
    }
  }

  public void betaThenAlpha() {
    synchronized (beta) {
      synchronized (alpha) {
      }
    }
  }
}

class SerialLooper {
  private final SerialLooperRegistry registry = new SerialLooperRegistry();
  private final HandlerThread thread = new HandlerThread("serial");
  private final Handler handler;

  SerialLooper() {
    thread.start();
    handler =
        new Handler(thread.getLooper()) {
          @Override
          public void handleMessage(Message msg) {
            if (msg.what == 1) {
              registry.FP_alphaThenBetaOk();
            } else {
              registry.betaThenAlpha();
            }
          }
        };
  }

  void post(int what) {
    handler.sendEmptyMessage(what);
  }
}

// The object holding the executor is created once, by the class initializer, but only static
// fields are recognised.
class SerialEagerA {
  static void FP_aThenBOk() {
    synchronized (SerialEagerA.class) {
      SerialEagerB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialEagerA.class) {
    }
  }
}

class SerialEagerB {
  static void FP_bThenAOk() {
    synchronized (SerialEagerB.class) {
      SerialEagerA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialEagerB.class) {
    }
  }
}

class SerialEager {
  private static final SerialEager INSTANCE = new SerialEager();
  private final ExecutorService serial = Executors.newSingleThreadExecutor();

  private SerialEager() {}

  static SerialEager get() {
    return INSTANCE;
  }

  void first() {
    serial.execute(() -> SerialEagerA.FP_aThenBOk());
  }

  void second() {
    serial.execute(() -> SerialEagerB.FP_bThenAOk());
  }
}

// One private constructor and one place that calls it, but that place runs on every call: two
// objects, two threads.
class SerialRepeatedA {
  static void aThenBBad() {
    synchronized (SerialRepeatedA.class) {
      SerialRepeatedB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialRepeatedA.class) {
    }
  }
}

class SerialRepeatedB {
  static void bThenABad() {
    synchronized (SerialRepeatedB.class) {
      SerialRepeatedA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialRepeatedB.class) {
    }
  }
}

class SerialRepeated {
  private final ExecutorService serial = Executors.newSingleThreadExecutor();

  private SerialRepeated() {}

  static SerialRepeated make() {
    return new SerialRepeated();
  }

  void first() {
    serial.execute(() -> SerialRepeatedA.aThenBBad());
  }

  void second() {
    serial.execute(() -> SerialRepeatedB.bThenABad());
  }

  static void twoObjects() {
    make().first();
    make().second();
  }
}

// The final field may hold a pool: on one path the single-thread executor is replaced first.
class SerialOriginA {
  static void aThenBBad() {
    synchronized (SerialOriginA.class) {
      SerialOriginB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialOriginA.class) {
    }
  }
}

class SerialOriginB {
  static void bThenABad() {
    synchronized (SerialOriginB.class) {
      SerialOriginA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialOriginB.class) {
    }
  }
}

class SerialOrigin {
  private static final ExecutorService serial;

  static {
    ExecutorService chosen = Executors.newSingleThreadExecutor();
    if (Boolean.getBoolean("pool")) {
      chosen = Executors.newFixedThreadPool(2);
    }
    serial = chosen;
  }

  void first() {
    serial.execute(() -> SerialOriginA.aThenBBad());
  }

  void second() {
    serial.execute(() -> SerialOriginB.bThenABad());
  }
}

// The task is handed to submit as its result, not as the task, and then runs on a thread.
class SerialResultA {
  static void aThenBBad() {
    synchronized (SerialResultA.class) {
      SerialResultB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialResultA.class) {
    }
  }
}

class SerialResultB {
  static void bThenABad() {
    synchronized (SerialResultB.class) {
      SerialResultA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialResultB.class) {
    }
  }
}

class SerialResult {
  private static final ExecutorService serial = Executors.newSingleThreadExecutor();

  void both() throws Exception {
    Runnable task = () -> SerialResultA.aThenBBad();
    Future<Runnable> handed = serial.submit(() -> {}, task);
    new Thread(handed.get()).start();
    serial.execute(() -> SerialResultB.bThenABad());
  }
}

// The method running the first order is also reached through an interface that only a subclass,
// in another file, implements, from a plain thread.
class SerialDispatchA {
  static void aThenBBad() {
    synchronized (SerialDispatchA.class) {
      SerialDispatchB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialDispatchA.class) {
    }
  }
}

class SerialDispatchB {
  static void bThenABad() {
    synchronized (SerialDispatchB.class) {
      SerialDispatchA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialDispatchB.class) {
    }
  }
}

class SerialDispatchParent {
  public void work() {
    SerialDispatchA.aThenBBad();
  }
}

class SerialDispatch {
  private static final ExecutorService serial = Executors.newSingleThreadExecutor();

  void first() {
    serial.execute(() -> new SerialDispatchParent().work());
  }

  void second() {
    serial.execute(() -> SerialDispatchB.bThenABad());
  }
}

// main submits itself to the executor, but the JVM also enters it on the main thread.
class SerialEntryA {
  static void aThenBBad() {
    synchronized (SerialEntryA.class) {
      SerialEntryB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialEntryA.class) {
    }
  }
}

class SerialEntryB {
  static void bThenABad() {
    synchronized (SerialEntryB.class) {
      SerialEntryA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialEntryB.class) {
    }
  }
}

class SerialEntry {
  private static final ExecutorService serial = Executors.newSingleThreadExecutor();

  public static void main(String[] args) {
    if (args != null) {
      serial.execute(() -> main(null));
      serial.execute(() -> SerialEntryB.bThenABad());
    }
    SerialEntryA.aThenBBad();
  }
}

// The only visible call of the task is inside the executor, but it also escapes to reflection.
interface SerialAction {
  void run();
}

class SerialEscapeA {
  static void aThenBBad() {
    synchronized (SerialEscapeA.class) {
      SerialEscapeB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialEscapeA.class) {
    }
  }
}

class SerialEscapeB {
  static void bThenABad() {
    synchronized (SerialEscapeB.class) {
      SerialEscapeA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialEscapeB.class) {
    }
  }
}

class SerialEscape {
  private static final ExecutorService serial = Executors.newSingleThreadExecutor();

  void both() throws Exception {
    SerialAction action = () -> SerialEscapeA.aThenBBad();
    serial.execute(() -> action.run());
    serial.execute(() -> SerialEscapeB.bThenABad());
    SerialAction.class.getMethod("run").invoke(action);
  }
}

// A getter that does not always publish what it creates: each call may build a new owner.
class SerialPublishA {
  static void aThenBBad() {
    synchronized (SerialPublishA.class) {
      SerialPublishB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialPublishA.class) {
    }
  }
}

class SerialPublishB {
  static void bThenABad() {
    synchronized (SerialPublishB.class) {
      SerialPublishA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialPublishB.class) {
    }
  }
}

class SerialPublish {
  private static SerialPublish sole;
  private final ExecutorService serial = Executors.newSingleThreadExecutor();

  private SerialPublish() {}

  static synchronized SerialPublish get(boolean publish) {
    if (sole != null) {
      return sole;
    }
    SerialPublish fresh = new SerialPublish();
    if (publish) {
      sole = fresh;
    }
    return fresh;
  }

  void first() {
    serial.execute(() -> SerialPublishA.aThenBBad());
  }

  void second() {
    serial.execute(() -> SerialPublishB.bThenABad());
  }

  static void twoObjects() {
    get(false).first();
    get(false).second();
  }
}

// The singleton's field is reset by reflection between the two submissions.
class SerialResetA {
  static void aThenBBad() {
    synchronized (SerialResetA.class) {
      SerialResetB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialResetA.class) {
    }
  }
}

class SerialResetB {
  static void bThenABad() {
    synchronized (SerialResetB.class) {
      SerialResetA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialResetB.class) {
    }
  }
}

class SerialReset {
  private static SerialReset sole;
  private final ExecutorService serial = Executors.newSingleThreadExecutor();

  private SerialReset() {}

  static synchronized SerialReset get() {
    if (sole == null) {
      sole = new SerialReset();
    }
    return sole;
  }

  void first() {
    serial.execute(() -> SerialResetA.aThenBBad());
  }

  void second() {
    serial.execute(() -> SerialResetB.bThenABad());
  }

  static void resetBetween() throws Exception {
    get().first();
    SerialReset.class.getDeclaredField("sole").set(null, null);
    get().second();
  }
}

// The executor is a parameter, replaced by the serial one only on one branch.
class SerialFormalA {
  static void aThenBBad() {
    synchronized (SerialFormalA.class) {
      SerialFormalB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialFormalA.class) {
    }
  }
}

class SerialFormalB {
  static void bThenABad() {
    synchronized (SerialFormalB.class) {
      SerialFormalA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialFormalB.class) {
    }
  }
}

class SerialFormal {
  private static final ExecutorService serial = Executors.newSingleThreadExecutor();
  private static final ExecutorService pool = Executors.newFixedThreadPool(2);

  static void launch(ExecutorService executor, boolean replace, Runnable task) {
    if (replace) {
      executor = serial;
    }
    executor.execute(task);
  }

  void first() {
    launch(pool, false, () -> SerialFormalA.aThenBBad());
  }

  void second() {
    serial.execute(() -> SerialFormalB.bThenABad());
  }
}

// A named task class is run inside the executor and also by a thread the JDK starts.
class SerialNamedA {
  static void aThenBBad() {
    synchronized (SerialNamedA.class) {
      SerialNamedB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialNamedA.class) {
    }
  }
}

class SerialNamedB {
  static void bThenABad() {
    synchronized (SerialNamedB.class) {
      SerialNamedA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialNamedB.class) {
    }
  }
}

class SerialNamedTask implements Runnable {
  @Override
  public void run() {
    SerialNamedA.aThenBBad();
  }
}

class SerialNamed {
  private static final ExecutorService serial = Executors.newSingleThreadExecutor();

  static void invoke(Runnable task) {
    task.run();
  }

  void both() {
    SerialNamedTask task = new SerialNamedTask();
    serial.execute(() -> invoke(task));
    new Thread(task).start();
    serial.execute(() -> SerialNamedB.bThenABad());
  }
}

// A custom interface whose default run() hands the work to a new thread.
interface SerialForwarding {
  void work();

  default void run() {
    new Thread(this::work).start();
  }
}

class SerialForwardA {
  static void aThenBBad() {
    synchronized (SerialForwardA.class) {
      SerialForwardB.lockB();
    }
  }

  static void lockA() {
    synchronized (SerialForwardA.class) {
    }
  }
}

class SerialForwardB {
  static void bThenABad() {
    synchronized (SerialForwardB.class) {
      SerialForwardA.lockA();
    }
  }

  static void lockB() {
    synchronized (SerialForwardB.class) {
    }
  }
}

class SerialForward {
  private static final ExecutorService serial = Executors.newSingleThreadExecutor();

  void both() {
    SerialForwarding forwarding = () -> SerialForwardA.aThenBBad();
    serial.execute(() -> forwarding.run());
    serial.execute(() -> SerialForwardB.bThenABad());
  }
}
