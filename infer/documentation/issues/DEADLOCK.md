This error is reported in Java, and in C, C++, and Objective-C code that uses
pthread mutexes or the C++ standard library mutexes. A deadlock occurs when two
distinct threads try to acquire the same two distinct lock objects in reverse
orders. The following code illustrates a textbook example. Of course, in real
deadlocks, the lock acquisitions may be separated by deeply nested call chains.

```java
  public void lockAThenB() {
    synchronized(lockA) {
      synchronized(lockB) {
       // do something with both resources
      }
    }
  }

  public void lockBThenA() {
    synchronized(lockB) {
      synchronized(lockA) {
       // do something with both resources
      }
    }
  }
```

Here, `lockA` and `lockB` refer to the same objects in both methods. Acquiring
unrelated lock objects in the two threads does not form this cycle.

Longer cycles deadlock in the same way: three threads taking `lockA` then
`lockB`, `lockB` then `lockC`, and `lockC` then `lockA` can each hold one lock
while waiting for the next, although no two of them take the same two locks in
reverse orders. Infer also reports such cycles of three locks, when each lock of
the cycle is identified exactly rather than through a possible alias, and each
thread holds its lock in a mode that excludes the next thread's acquisition:
readers sharing a lock do not wait for each other. They are
found among the procedures of one file, or of the whole program with
`--starvation-whole-program`, which is also the only mode that finds them in
Java. Cycles of four or more locks are not reported.

The standard solution to a deadlock is to fix an order of lock acquisition and
adhere to that order in all cases. Another solution may be to shrink the
critical sections (i.e., the code executing under lock) to the minimum required.

Old-style containers such as `Vector` are synchronized on the object monitor,
which means that deadlocks can occur even without explicit synchronisation on
both threads. For instance:

```java
  public void lockAThenAddToVector() {
    synchronized(lockA) {
      vector.add(object);
    }
  }

  public void lockVectorThenA() {
    synchronized(vector) {
      synchronized(lockA) {
       // do something with both resources
      }
    }
  }
```

Infer has support for detecting these deadlocks too.

To suppress reports of deadlocks in a method `m()` use the
`@SuppressLint("DEADLOCK")` annotation, as follows:

```java
  import android.annotation.SuppressLint;

  @SuppressLint("DEADLOCK")
  public void m() {
  ...
  }
```
