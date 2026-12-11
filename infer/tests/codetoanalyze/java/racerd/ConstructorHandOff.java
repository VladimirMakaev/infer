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
import java.util.concurrent.ArrayBlockingQueue;
import java.util.concurrent.BlockingQueue;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.Executor;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.RejectedExecutionException;
import java.util.concurrent.SynchronousQueue;
import java.util.concurrent.ThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;

// A constructor owns [this] until it hands [this] to another thread. Writes before the hand-off
// happen before everything the other thread does; a later write races with that thread when the
// thread touches the same field. Only a thread or an executor built in the procedure proves that
// the code runs on another thread.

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

class ConstructorWritesAfterStartingSynchronizedRunnableBad implements Runnable {
  int mCount;

  ConstructorWritesAfterStartingSynchronizedRunnableBad() {
    new Thread(this).start();
    mCount = 2;
  }

  // writes only
  @Override
  public synchronized void run() {
    mCount = 1;
  }
}

class ConstructorWritesAfterStartingThreadSubclassBad {
  int mCount;

  ConstructorWritesAfterStartingThreadSubclassBad() {
    new Worker(this).start();
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }

  static final class Worker extends Thread {
    private final ConstructorWritesAfterStartingThreadSubclassBad mTarget;

    Worker(ConstructorWritesAfterStartingThreadSubclassBad target) {
      mTarget = target;
    }

    @Override
    public void run() {
      mTarget.work();
    }
  }
}

class FN_ConstructorWritesAfterSubmittingToUnknownExecutorBad {
  int mCount;

  // an executor built elsewhere may run the task in the calling thread, so it proves nothing
  FN_ConstructorWritesAfterSubmittingToUnknownExecutorBad(ExecutorService executor) {
    executor.submit(this::work);
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterSubmittingToExecutorsPoolBad {
  int mCount;

  ConstructorWritesAfterSubmittingToExecutorsPoolBad() {
    ExecutorService pool = Executors.newFixedThreadPool(2);
    pool.submit(this::work);
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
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

class ConstructorWritesAfterExecutingOnThreadPoolBad {
  int mCount;

  ConstructorWritesAfterExecutingOnThreadPoolBad() {
    ThreadPoolExecutor pool =
        new ThreadPoolExecutor(1, 1, 0, TimeUnit.SECONDS, new LinkedBlockingQueue<Runnable>());
    pool.execute(this::work);
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterSubmittingToFieldPoolBad {
  private final ExecutorService mPool = Executors.newSingleThreadExecutor();
  int mCount;

  ConstructorWritesAfterSubmittingToFieldPoolBad() {
    mPool.submit(this::work);
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

// a saturated pool that runs a rejected task in the calling thread
class ConstructorWritesAfterSubmittingToCallerRunsPoolOk {
  int mCount;

  ConstructorWritesAfterSubmittingToCallerRunsPoolOk() {
    ThreadPoolExecutor pool =
        new ThreadPoolExecutor(
            1,
            1,
            0,
            TimeUnit.SECONDS,
            new SynchronousQueue<Runnable>(),
            new ThreadPoolExecutor.CallerRunsPolicy());
    pool.submit(this::work);
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterSubmittingToReconfiguredPoolOk {
  int mCount;

  ConstructorWritesAfterSubmittingToReconfiguredPoolOk() {
    ThreadPoolExecutor pool =
        new ThreadPoolExecutor(1, 1, 0, TimeUnit.SECONDS, new SynchronousQueue<Runnable>());
    pool.setRejectedExecutionHandler(new ThreadPoolExecutor.CallerRunsPolicy());
    pool.submit(this::work);
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class FN_ConstructorWritesAfterPublishingBad {
  static volatile FN_ConstructorWritesAfterPublishingBad sInstance;

  int mCount;

  // a store into a shared slot gives [this] only to a thread that reads the slot, which is not
  // looked for: such a store is not a hand-off
  FN_ConstructorWritesAfterPublishingBad() {
    sInstance = this;
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class FN_ConstructorWritesAfterPublishingUnderLockBad {
  static final Object LOCK = new Object();
  static FN_ConstructorWritesAfterPublishingUnderLockBad sInstance;

  int mCount;

  // as above
  FN_ConstructorWritesAfterPublishingUnderLockBad() {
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

class ConstructorWritesAfterAcceptedOfferBad {
  static final BlockingQueue<ConstructorWritesAfterAcceptedOfferBad> QUEUE =
      new ArrayBlockingQueue<>(1);

  int mCount;

  ConstructorWritesAfterAcceptedOfferBad() {
    if (QUEUE.offer(this)) {
      mCount = 2;
    }
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterFailedOfferOk {
  static final BlockingQueue<ConstructorWritesAfterFailedOfferOk> QUEUE =
      new ArrayBlockingQueue<>(1);

  int mCount;

  ConstructorWritesAfterFailedOfferOk() {
    if (!QUEUE.offer(this)) {
      mCount = 2;
    }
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

  ConstructorWritesAfterGettingFutureOk() throws Exception {
    Future<?> future = Executors.newSingleThreadExecutor().submit(this::work);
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

class ConstructorWritesAfterSubmittingToFieldInlineExecutorOk {
  private final ExecutorService mService = new InlineExecutorService();
  int mCount;

  ConstructorWritesAfterSubmittingToFieldInlineExecutorOk() {
    mService.submit(this::work);
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterSubmittingToFactoryExecutorOk {
  int mCount;

  ConstructorWritesAfterSubmittingToFactoryExecutorOk() {
    executor().submit(this::work);
    mCount = 2;
  }

  private static ExecutorService executor() {
    return new InlineExecutorService();
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterSubmittingToFactoryPoolBad {
  int mCount;

  ConstructorWritesAfterSubmittingToFactoryPoolBad() {
    pool().submit(this::work);
    mCount = 2;
  }

  private static ExecutorService pool() {
    return Executors.newCachedThreadPool();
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

// A timed get that returns proves that the task finished; one that times out throws.

class ConstructorWritesAfterTimedGetBad {
  int mCount;

  ConstructorWritesAfterTimedGetBad() throws Exception {
    Future<?> future = Executors.newSingleThreadExecutor().submit(this::work);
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

class ConstructorWritesAfterUncaughtTimedGetOk {
  int mCount;

  ConstructorWritesAfterUncaughtTimedGetOk() throws Exception {
    Executors.newSingleThreadExecutor().submit(this::work).get(1, TimeUnit.MILLISECONDS);
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterInterruptedGetBad {
  int mCount;

  ConstructorWritesAfterInterruptedGetBad() throws Exception {
    Future<?> future = Executors.newSingleThreadExecutor().submit(this::work);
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

class ConstructorWritesAfterNestedInterruptedGetBad {
  int mCount;

  ConstructorWritesAfterNestedInterruptedGetBad() throws Exception {
    Future<?> future = Executors.newSingleThreadExecutor().submit(this::work);
    try {
      try {
        future.get();
      } catch (InterruptedException interrupted) {
        throw interrupted;
      }
    } catch (InterruptedException ignored) {
      // the task may still run
    }
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesInsideTryAfterGetOk {
  int mCount;

  ConstructorWritesInsideTryAfterGetOk() throws Exception {
    Future<?> future = Executors.newSingleThreadExecutor().submit(this::work);
    try {
      future.get();
      mCount = 2;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterGetWhoseHandlerThrowsOk {
  int mCount;

  ConstructorWritesAfterGetWhoseHandlerThrowsOk() throws Exception {
    Future<?> future = Executors.newSingleThreadExecutor().submit(this::work);
    try {
      future.get();
    } catch (InterruptedException e) {
      throw new IllegalStateException(e);
    }
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterRetryingInterruptedGetOk {
  int mCount;

  ConstructorWritesAfterRetryingInterruptedGetOk() throws Exception {
    Future<?> future = Executors.newSingleThreadExecutor().submit(this::work);
    while (true) {
      try {
        future.get();
        break;
      } catch (InterruptedException e) {
        // wait again
      }
    }
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

// Waiting inside a helper, for a task of the helper or of the caller.

class ConstructorWritesAfterHelpersGetIsInterruptedBad {
  int mCount;

  ConstructorWritesAfterHelpersGetIsInterruptedBad() throws Exception {
    try {
      submitAndWait();
    } catch (InterruptedException e) {
      // the helper's get was interrupted while the task may still run
    }
    mCount = 2;
  }

  private void submitAndWait() throws Exception {
    Executors.newSingleThreadExecutor().submit(this::work).get();
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterHelpersTimedGetTimesOutBad {
  int mCount;

  ConstructorWritesAfterHelpersTimedGetTimesOutBad() throws Exception {
    try {
      submitAndWait();
    } catch (TimeoutException e) {
      // the task may still run
    }
    mCount = 2;
  }

  private void submitAndWait() throws Exception {
    Executors.newSingleThreadExecutor().submit(this::work).get(1, TimeUnit.MILLISECONDS);
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterHelperGetsFutureOk {
  int mCount;

  ConstructorWritesAfterHelperGetsFutureOk() throws Exception {
    submitAndWait();
    mCount = 2;
  }

  private void submitAndWait() throws Exception {
    Executors.newSingleThreadExecutor().submit(this::work).get();
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterHelperGetsCallersFutureOk {
  int mCount;

  ConstructorWritesAfterHelperGetsCallersFutureOk() throws Exception {
    Future<?> future = Executors.newSingleThreadExecutor().submit(this::work);
    waitFor(future);
    mCount = 2;
  }

  private static void waitFor(Future<?> future) throws Exception {
    future.get();
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterHelperThatGetsOrThrowsOk {
  int mCount;

  ConstructorWritesAfterHelperThatGetsOrThrowsOk(boolean check) throws Exception {
    Future<?> future = Executors.newSingleThreadExecutor().submit(this::work);
    waitFor(future, check);
    mCount = 2;
  }

  private static void waitFor(Future<?> future, boolean check) throws Exception {
    if (check) {
      future.get();
      return;
    }
    throw new IllegalStateException();
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterHelperMayNotGetCallersFutureBad {
  int mCount;

  ConstructorWritesAfterHelperMayNotGetCallersFutureBad(boolean wait) throws Exception {
    Future<?> future = Executors.newSingleThreadExecutor().submit(this::work);
    maybeWaitFor(future, wait);
    mCount = 2;
  }

  private static void maybeWaitFor(Future<?> future, boolean wait) throws Exception {
    if (wait) {
      future.get();
    }
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterHelperSwallowsInterruptedGetBad {
  int mCount;

  ConstructorWritesAfterHelperSwallowsInterruptedGetBad() throws Exception {
    Future<?> future = Executors.newSingleThreadExecutor().submit(this::work);
    waitFor(future);
    mCount = 2;
  }

  // returns normally when interrupted, while the task may still run
  private static void waitFor(Future<?> future) throws Exception {
    try {
      future.get();
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterGettingReturnedFutureOk {
  int mCount;

  ConstructorWritesAfterGettingReturnedFutureOk() throws Exception {
    startWork().get();
    mCount = 2;
  }

  private Future<?> startWork() {
    return Executors.newSingleThreadExecutor().submit(this::work);
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterIgnoringReturnedFutureBad {
  int mCount;

  ConstructorWritesAfterIgnoringReturnedFutureBad() {
    startWork();
    mCount = 2;
  }

  private Future<?> startWork() {
    return Executors.newSingleThreadExecutor().submit(this::work);
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterSubmittingToPoolGivenAwayOk {
  int mCount;

  ConstructorWritesAfterSubmittingToPoolGivenAwayOk() {
    ThreadPoolExecutor pool =
        new ThreadPoolExecutor(1, 1, 0, TimeUnit.SECONDS, new SynchronousQueue<Runnable>());
    configure(pool);
    pool.submit(this::work);
    mCount = 2;
  }

  // the pool may now run a rejected task in the calling thread
  private static void configure(ThreadPoolExecutor pool) {
    pool.setRejectedExecutionHandler(new ThreadPoolExecutor.CallerRunsPolicy());
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterStartingSubclassedTaskBad {
  int mCount;

  ConstructorWritesAfterStartingSubclassedTaskBad() {
    new Thread(new Task(this)).start();
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }

  static class OwnedTask implements Runnable {
    final ConstructorWritesAfterStartingSubclassedTaskBad mOwner;

    OwnedTask(ConstructorWritesAfterStartingSubclassedTaskBad owner) {
      mOwner = owner;
    }

    @Override
    public void run() {}
  }

  // keeps the owner through the constructor of its superclass
  static final class Task extends OwnedTask {
    Task(ConstructorWritesAfterStartingSubclassedTaskBad owner) {
      super(owner);
    }

    @Override
    public void run() {
      mOwner.work();
    }
  }
}

class ConstructorWritesAfterQueueingToOwnQueueOk {
  int mCount;

  ConstructorWritesAfterQueueingToOwnQueueOk() throws InterruptedException {
    BlockingQueue<Object> queue = new LinkedBlockingQueue<>();
    queue.put(this); // no other thread can take from a queue that never left the constructor
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterQueueingToSharedQueueBad {
  static final BlockingQueue<Object> QUEUE = new LinkedBlockingQueue<>();

  int mCount;

  ConstructorWritesAfterQueueingToSharedQueueBad() throws InterruptedException {
    QUEUE.put(this);
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

// Waiting through a copy of the handle, and through helpers.

class ConstructorWritesAfterGettingFutureThatWasCopiedOk {
  int mCount;

  ConstructorWritesAfterGettingFutureThatWasCopiedOk() throws Exception {
    Future<?> original = Executors.newSingleThreadExecutor().submit(this::work);
    Future<?> copy = original;
    original.get();
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterHelperWaitsForHelpersFutureOk {
  int mCount;

  ConstructorWritesAfterHelperWaitsForHelpersFutureOk() throws Exception {
    Future<?> future = launch(this);
    waitFor(future);
    mCount = 2;
  }

  private static Future<?> launch(ConstructorWritesAfterHelperWaitsForHelpersFutureOk owner) {
    return Executors.newSingleThreadExecutor().submit(owner::work);
  }

  private static void waitFor(Future<?> future) throws Exception {
    future.get();
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterHelperWaitsForEitherFutureBad {
  int mCount;

  ConstructorWritesAfterHelperWaitsForEitherFutureBad(boolean choose) throws Exception {
    Future<?> running = Executors.newSingleThreadExecutor().submit(this::work);
    Future<?> done = CompletableFuture.completedFuture(null);
    waitForEither(running, done, choose);
    mCount = 2;
  }

  // waits for one of the two only
  private static void waitForEither(Future<?> first, Future<?> second, boolean choose)
      throws Exception {
    Future<?> selected = choose ? first : second;
    selected.get();
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterOverridableWaitBad {
  int mCount;

  ConstructorWritesAfterOverridableWaitBad(Waiter waiter) throws Exception {
    Future<?> future = Executors.newSingleThreadExecutor().submit(this::work);
    waiter.waitFor(future);
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }

  static class Waiter {
    public void waitFor(Future<?> future) throws Exception {
      future.get();
    }
  }

  // an override may return without waiting
  static class NoWait extends Waiter {
    @Override
    public void waitFor(Future<?> future) {}
  }
}

class ConstructorWritesAfterWaitingForLastOfTwoSubmissionsBad {
  int mCount;

  ConstructorWritesAfterWaitingForLastOfTwoSubmissionsBad() throws Exception {
    ExecutorService pool = Executors.newFixedThreadPool(2);
    Future<?> current = null;
    for (int i = 0; i < 2; ++i) {
      current = pool.submit(this::work);
    }
    current.get(); // the first task may still run
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesInTimeoutHandlerBad {
  int mCount;

  ConstructorWritesInTimeoutHandlerBad() throws Exception {
    Future<?> future = Executors.newSingleThreadExecutor().submit(this::work);
    try {
      future.get(1, TimeUnit.NANOSECONDS);
    } catch (TimeoutException e) {
      mCount = 2; // the task may still run
    }
  }

  synchronized void work() {
    mCount++;
  }
}

// How the executor was built must hold on every path, through every alias.

class ConstructorWritesAfterReconfiguringPoolThroughAliasOk {
  int mCount;

  ConstructorWritesAfterReconfiguringPoolThroughAliasOk() {
    ThreadPoolExecutor pool =
        new ThreadPoolExecutor(1, 1, 0, TimeUnit.SECONDS, new LinkedBlockingQueue<Runnable>());
    ThreadPoolExecutor alias = pool;
    alias.setRejectedExecutionHandler((task, executor) -> task.run());
    pool.shutdown();
    pool.submit(this::work); // rejected, so run in the calling thread
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterReconfiguringShutDownPoolOk {
  int mCount;

  ConstructorWritesAfterReconfiguringShutDownPoolOk() {
    ThreadPoolExecutor pool =
        new ThreadPoolExecutor(1, 1, 0, TimeUnit.SECONDS, new LinkedBlockingQueue<Runnable>());
    pool.setRejectedExecutionHandler((task, executor) -> task.run());
    pool.shutdown();
    pool.submit(this::work);
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesAfterSubmittingToPoolOrInlineExecutorOk {
  int mCount;

  ConstructorWritesAfterSubmittingToPoolOrInlineExecutorOk(boolean choose) {
    ExecutorService executor = choose ? shutDownPool() : new InlineExecutorService();
    try {
      executor.submit(this::work);
    } catch (RejectedExecutionException rejected) {
      return;
    }
    mCount = 2;
  }

  private static ExecutorService shutDownPool() {
    ExecutorService pool = Executors.newSingleThreadExecutor();
    pool.shutdown();
    return pool;
  }

  synchronized void work() {
    mCount++;
  }
}

class ConstructorWritesInlineThenAfterStartingThreadBad {
  static class Box {
    int mCount;
  }

  Box mBox = new Box();

  ConstructorWritesInlineThenAfterStartingThreadBad(Box shared) {
    ThreadPoolExecutor pool =
        new ThreadPoolExecutor(1, 1, 0, TimeUnit.SECONDS, new LinkedBlockingQueue<Runnable>());
    ThreadPoolExecutor alias = pool;
    alias.setRejectedExecutionHandler((task, executor) -> task.run());
    pool.shutdown();
    pool.submit(this::work);
    mBox.mCount = 2; // the task ran in this thread
    mBox = shared;
    new Thread(this::work).start();
    mBox.mCount = 3; // races with the started thread: the reported write
  }

  synchronized void work() {
    mBox.mCount = 1;
  }
}

// Other shapes.

class ConstructorWritesFieldOfFieldTheThreadDoesNotTouchOk {
  static class Data {
    int mA;
    int mB;
  }

  final Data mData = new Data();

  ConstructorWritesFieldOfFieldTheThreadDoesNotTouchOk() {
    new Thread(this::work).start();
    setB();
  }

  void setB() {
    mData.mB = 2;
  }

  synchronized void work() {
    mData.mA = 1;
  }
}

class ConstructorWritesAfterSubmittingToUnwaitedPoolBad {
  int mCount;

  ConstructorWritesAfterSubmittingToUnwaitedPoolBad() {
    Executors.newSingleThreadExecutor().submit(this::work);
    mCount = 2;
  }

  // control: reported without the hand-off too
  void updateBad() {
    mCount = 3;
  }

  synchronized void work() {
    mCount = 1;
  }
}

class ConstructorPublishesToSlotWithoutReaderOk {
  private static volatile ConstructorPublishesToSlotWithoutReaderOk sSlot;

  int mCount;

  ConstructorPublishesToSlotWithoutReaderOk() {
    sSlot = this;
    mCount = 2;
    work();
  }

  synchronized void work() {
    mCount = 1;
  }
}

class ConstructorWritesAfterWaitingForLastOfRepeatedSubmissionsBad {
  int mCount;

  ConstructorWritesAfterWaitingForLastOfRepeatedSubmissionsBad() throws Exception {
    ExecutorService pool = Executors.newFixedThreadPool(2);
    Future<?> current;
    int i = 0;
    do {
      current = pool.submit(this::work);
      i++;
    } while (i < 2);
    current.get(); // the first task may still run
    mCount = 2;
  }

  synchronized void work() {
    mCount++;
  }
}
