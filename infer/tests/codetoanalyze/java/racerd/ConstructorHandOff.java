/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.checkers;

import com.google.common.util.concurrent.MoreExecutors;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.AbstractExecutorService;
import java.util.concurrent.BlockingQueue;
import java.util.concurrent.Executor;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Future;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.ThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;

// A constructor owns [this] until it hands [this] to another thread. Writes before the hand-off
// happen before everything the other thread does; a later write races with that thread when the
// thread touches the same field.

class ConstructorWritesBeforeStartingThreadOk {
  int mCount;

  ConstructorWritesBeforeStartingThreadOk() {
    mCount = 1;
    new Thread(this::work).start();
  }

  synchronized void work() {
    mCount++;
  }

  // control: an ordinary unsynchronized write still races with work()
  void setCountBad(int count) {
    mCount = count;
  }
}

class ConstructorWritesAfterStartingThreadBad {
  int mCount;

  ConstructorWritesAfterStartingThreadBad() {
    new Thread(this::work).start();
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterStartingWrappedTaskBad {
  int mCount;

  ConstructorWritesAfterStartingWrappedTaskBad() {
    Runnable task =
        new Runnable() {
          @Override
          public void run() {
            work();
          }
        };
    Thread thread = new Thread(task);
    thread.start();
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterSubmittingTaskBad {
  int mCount;

  ConstructorWritesAfterSubmittingTaskBad(ExecutorService executor) {
    executor.submit(this::work);
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterPublishingBad {
  static volatile ConstructorWritesAfterPublishingBad sInstance;

  int mCount;

  ConstructorWritesAfterPublishingBad() {
    sInstance = this;
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterPublishingUnderLockBad {
  static final Object LOCK = new Object();
  static ConstructorWritesAfterPublishingUnderLockBad sInstance;

  int mCount;

  ConstructorWritesAfterPublishingUnderLockBad() {
    synchronized (LOCK) {
      sInstance = this;
    }
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterQueueingBad {
  int mCount;

  ConstructorWritesAfterQueueingBad(BlockingQueue<Object> queue) {
    queue.offer(this);
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterHelperStartsThreadBad {
  int mCount;

  ConstructorWritesAfterHelperStartsThreadBad() {
    launch();
    mCount = 2;
  }

  private void launch() {
    new Thread(this::work).start();
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterStartingFactoryTaskBad {
  int mCount;

  ConstructorWritesAfterStartingFactoryTaskBad() {
    new Thread(makeTask(this)).start();
    mCount = 2;
  }

  static Runnable makeTask(ConstructorWritesAfterStartingFactoryTaskBad owner) {
    return owner::work;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorHelperWritesAfterStartingThreadBad {
  int mCount;

  ConstructorHelperWritesAfterStartingThreadBad() {
    new Thread(this::work).start();
    setCount(2);
  }

  private void setCount(int count) {
    mCount = count;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterTimedJoinBad {
  int mCount;

  ConstructorWritesAfterTimedJoinBad() throws InterruptedException {
    Thread thread = new Thread(this::work);
    thread.start();
    thread.join(10); // may return before the thread finishes
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterJoiningThreadOk {
  int mCount;

  ConstructorWritesAfterJoiningThreadOk() throws InterruptedException {
    Thread thread = new Thread(this::work);
    thread.start();
    thread.join();
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterGettingFutureOk {
  int mCount;

  ConstructorWritesAfterGettingFutureOk(ExecutorService executor) throws Exception {
    Future<?> future = executor.submit(this::work);
    future.get();
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterStartingUnrelatedThreadOk {
  static final Runnable NOTHING = () -> {};

  int mCount;

  ConstructorWritesAfterStartingUnrelatedThreadOk() {
    new Thread(NOTHING).start();
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

// Executor.execute may run the task in the calling thread, as this one does.
class ConstructorWritesAfterInlineExecutorOk {
  int mCount;

  ConstructorWritesAfterInlineExecutorOk() {
    Executor inline = Runnable::run;
    inline.execute(this::work);
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterStartingWrapperThatDropsThisOk {
  int mCount;

  static final class DropsArgument implements Runnable {
    DropsArgument(ConstructorWritesAfterStartingWrapperThatDropsThisOk ignored) {}

    @Override
    public void run() {}
  }

  ConstructorWritesAfterStartingWrapperThatDropsThisOk() {
    new Thread(new DropsArgument(this)).start();
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesFieldTheThreadDoesNotTouchOk {
  int mCount;
  int mLimit;

  ConstructorWritesFieldTheThreadDoesNotTouchOk() {
    mLimit = 1;
    new Thread(this::readLimit).start();
    mCount = 2;
  }

  private void readLimit() {
    if (mLimit != 1) {
      throw new IllegalStateException();
    }
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorStoresThisInOwnVolatileFieldOk {
  private volatile ConstructorStoresThisInOwnVolatileFieldOk mSelf;
  int mCount;

  ConstructorStoresThisInOwnVolatileFieldOk() {
    mSelf = this;
    mCount = 2;
  }

  synchronized void work() {
    if (mSelf != null) {
      mCount++;
    }
  }
}

class ConstructorPassesThisToMethodNamedLikeLambdaOk {
  int mCount;

  ConstructorPassesThisToMethodNamedLikeLambdaOk() {
    new Thread(does$Lambda$NotKeep(this)).start();
    mCount = 2;
  }

  static Runnable does$Lambda$NotKeep(ConstructorPassesThisToMethodNamedLikeLambdaOk ignored) {
    return () -> {};
  }

  synchronized void work() {
    mCount++;
  }
}

class WorkerStarter {
  void startWorker() {
    new Thread(this::work).start();
  }

  synchronized void work() {}
}

class ConstructorStartsAnotherObjectOk {
  int mCount;

  // the started thread has [starter], not [this]
  ConstructorStartsAnotherObjectOk(WorkerStarter starter) {
    starter.startWorker();
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class FN_ConstructorWritesAfterStartingLambdaBodyBad {
  int mCount;

  // the body of a lambda is not analysed, so what the started thread touches is not known
  FN_ConstructorWritesAfterStartingLambdaBodyBad() {
    new Thread(() -> work()).start();
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

// An executor service whose execute runs the task in the calling thread.
final class InlineExecutorService extends AbstractExecutorService {
  @Override
  public void execute(Runnable task) {
    task.run();
  }

  @Override
  public void shutdown() {}

  @Override
  public List<Runnable> shutdownNow() {
    return Collections.emptyList();
  }

  @Override
  public boolean isShutdown() {
    return false;
  }

  @Override
  public boolean isTerminated() {
    return false;
  }

  @Override
  public boolean awaitTermination(long timeout, TimeUnit unit) {
    return false;
  }
}

class ConstructorWritesAfterInlineExecutorServiceOk {
  int mCount;

  ConstructorWritesAfterInlineExecutorServiceOk() {
    ExecutorService service = new InlineExecutorService();
    service.submit(this::work);
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterDirectExecutorServiceOk {
  int mCount;

  ConstructorWritesAfterDirectExecutorServiceOk() {
    ExecutorService service = MoreExecutors.newDirectExecutorService();
    service.submit(this::work);
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterStartingInlineThreadOk {
  int mCount;

  ConstructorWritesAfterStartingInlineThreadOk() {
    Thread thread = new InlineThread(this);
    thread.start();
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }

  // start() runs the task in the calling thread
  static final class InlineThread extends Thread {
    private final ConstructorWritesAfterStartingInlineThreadOk mTarget;

    InlineThread(ConstructorWritesAfterStartingInlineThreadOk target) {
      mTarget = target;
    }

    @Override
    public void start() {
      run();
    }

    @Override
    public void run() {
      mTarget.work();
    }
  }
}

class ConstructorWritesAfterSubmittingToThreadPoolBad {
  int mCount;

  ConstructorWritesAfterSubmittingToThreadPoolBad() {
    ExecutorService pool =
        new ThreadPoolExecutor(1, 1, 0, TimeUnit.SECONDS, new LinkedBlockingQueue<Runnable>());
    pool.submit(this::work);
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterTimedGetBad {
  int mCount;

  ConstructorWritesAfterTimedGetBad(ExecutorService executor) throws Exception {
    Future<?> future = executor.submit(this::work);
    try {
      future.get(1, TimeUnit.MILLISECONDS);
    } catch (TimeoutException e) {
      // the task may still run
    }
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterInterruptedGetBad {
  int mCount;

  ConstructorWritesAfterInterruptedGetBad(ExecutorService executor) throws Exception {
    Future<?> future = executor.submit(this::work);
    try {
      future.get();
    } catch (InterruptedException e) {
      // interrupted while the task may still run
    }
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterHelpersGetIsInterruptedBad {
  int mCount;

  ConstructorWritesAfterHelpersGetIsInterruptedBad(ExecutorService executor) throws Exception {
    try {
      submitAndWait(executor);
    } catch (InterruptedException e) {
      // the helper's get was interrupted while the task may still run
    }
    mCount = 2;
  }

  private void submitAndWait(ExecutorService executor) throws Exception {
    executor.submit(this::work).get();
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterHelpersTimedGetTimesOutBad {
  int mCount;

  ConstructorWritesAfterHelpersTimedGetTimesOutBad(ExecutorService executor) throws Exception {
    try {
      submitAndWait(executor);
    } catch (TimeoutException e) {
      // the task may still run
    }
    mCount = 2;
  }

  private void submitAndWait(ExecutorService executor) throws Exception {
    executor.submit(this::work).get(1, TimeUnit.MILLISECONDS);
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterHelperGetsFutureOk {
  int mCount;

  ConstructorWritesAfterHelperGetsFutureOk(ExecutorService executor) throws Exception {
    submitAndWait(executor);
    mCount = 2;
  }

  private void submitAndWait(ExecutorService executor) throws Exception {
    executor.submit(this::work).get();
  }

  synchronized void work() {
    mCount++;
  }
}

class FP_ConstructorWritesAfterUncaughtTimedGetOk {
  int mCount;

  // a timed get that returns proves that the task finished, and a timeout leaves the constructor,
  // but a timed get never ends a hand-off
  FP_ConstructorWritesAfterUncaughtTimedGetOk(ExecutorService executor) throws Exception {
    executor.submit(this::work).get(1, TimeUnit.MILLISECONDS);
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}
