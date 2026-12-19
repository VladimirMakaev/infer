This is an error reported on C++ and Objective C classes whenever:

- Some class method directly uses locking primitives (not transitively), or a
  defined method writes while protected by a required receiver-field capability.
- It has a public method which writes to some member `x` while holding a lock.
- It has a public method which reads `x` without holding a lock.

The above may happen through a chain of calls. Above, `x` may also be a
container (an array, a vector, etc).

These conditions describe the current reporting rule. RacerD tracks held-lock
counts and does not distinguish lock identities when pairing accesses. It can
miss a genuine race when the read and write hold different locks. Correct
synchronization requires at least one common lock held by both accesses.

A method annotated with the clang thread safety attribute `requires_capability`
(eg `REQUIRES(mu)`), meaning that its callers must hold `mu`, is reported on as
if `mu` were held on entry, so its writes count as writes under a lock. Calls
to it are checked with the locks that the caller holds.

Without direct lock use, new class-level evidence is limited to simple receiver
fields in available method bodies. Caller-supplied, global and complex capability
expressions retain the existing class-selection approximation.

A function that is not defined in the analyzed code takes or releases the
capabilities named by its `acquire_capability`, `release_capability` or
`try_acquire_capability` attribute (eg `ACQUIRE(mu)`), including the constructor
and destructor of a `scoped_lockable` guard.

A method with the clang attribute `no_thread_safety_analysis` that uses no lock
and no `guarded_by` field is not reported for the accesses that its own body
makes, unless a function it calls also accesses the same field, or may access it
through what the method passes to it, eg a reference to the field or `this`.
Unlike clang, RacerD still checks the other methods with the attribute. The
functions it calls are still checked through it, and its callers as before.

### Fixing Lock Consistency Violation reports

- Avoid the offending access (most often the read). Of course, this may not be
  possible.
- Use synchronization to protect the read, by using the same lock protecting the
  corresponding write.
- Make the method doing the read access private. This should silence the
  warning, since Infer looks for a pair of non-private methods. Objective-C:
  Infer considers a method as private if it's not exported in the header-file
  interface.
