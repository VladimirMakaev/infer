A field annotated with `@GuardedBy` is being accessed by a call-chain that starts at a non-private method without synchronization.

Example:

```java
class C {
  @GuardedBy("this")
  String f;

  void foo(String s) {
    f = s; // unprotected access here
  }
}
```

This check is enabled with `--racerd-guardedby`. In C++, it applies to fields annotated with the
clang thread safety attribute `guarded_by`, eg `int f __attribute__((guarded_by(mu)));`, in classes
with a method that directly uses locking primitives. As in clang, it does not apply to the
accesses that a method with the attribute `no_thread_safety_analysis` makes in its own body,
unless a function it calls may also race on the same field.

Action: Protect the offending access by acquiring the lock indicated by the `@GuardedBy(...)`.
