# Pending: deadlocks on lock-order cycles of three locks

Status: design only. Implementation is deferred. This note and the pending fixtures next to it
(`lock_cycles.cpp`, `lock_cycles_crossfile-1.cpp`, `lock_cycles_crossfile-2.cpp`, and
`lock_cycle_1.c` / `lock_cycle_2.c` in `../../c/starvation`) are
the package to start from. Every fixture is silent today and changes no golden. Do not ship this
note: fold what remains true into the code comments and into `DEADLOCK.md` when the search lands.

## The gap

`CriticalPair.may_deadlock` (`starvationDomain.ml`) asks for ONE other critical pair that holds
the lock this one acquires AND acquires the lock this one holds. Three threads taking a then b, b
then c and c then a form a real cycle, which a thread sanitizer reports, but no two of them invert
each other, so the check is silent:
- in the per-file mode (the file's peers, `FilePeers` and `reporting` in `starvation.ml`);
- in the whole-program mode (`StarvationGlobalAnalysis.report`).

## Proposed semantics

1. **Graph.** An edge h -> a comes from a reportable `LockAcquire` pair holding h and acquiring a.
   Self re-locks are skipped. Try-locks add no edge: they already leave the lock state unchanged.
   Participants are the pairs the pairwise path uses: the file's peers, or the whole-program work
   set.
2. **Strong junctions.** Edge i acquires a lock that edge i+1 holds, by `Lock.equal_across_threads`.
   The `FilePeers` last-field key is only an index: in `conditional_release_guard.cpp` every lock
   normalises to one key. Locks that may denote distinct objects (arrays, opaque) are not used at a
   junction. Two-lock inversions keep today's may-alias identification.
3. **Validity over every pair of participants.**
   - Their threads can run in parallel.
   - They hold no lock in common (an outer gate lock).
   - The k locks are distinct.
4. **Which cycles.** For each edge, take the shortest valid cycle of length 3..K through it. Skip
   an edge that already lies on a valid two-lock inversion. This gives at most one candidate per
   edge.
5. **Key and dedup.** Add a cycle variant to `CanonicalKey`: the canonical locks, rotated so the
   least comes first. Rotation only, because a->b->c and a->c->b are different cycles. Cycles go
   through the existing per-file `DeadlockMap`, earliest site first, so callers repeating a step
   collapse into one row.
6. **Report.**
   - Issue type DEADLOCK, at the earliest acquisition site, with one trace per participant
     (`[Trace 1]`..`[Trace k]`).
   - Message along the lines of "`f` (Trace 1), `g` (Trace 2) and `h` (Trace 3) acquire locks `a`,
     `b` and `c` in a cycle", plus today's "Reported once for ... in this file." suffix.
   - Ties are broken by location, procedure and message.
7. **Bound.** K = 3, as a constant (no new option). Each search has a candidate budget; hitting it
   stops the search, which can only lose cycles, and bumps a stats counter.
8. **Hooks.** At the end of `reporting` (per file), and in `StarvationGlobalAnalysis.report` before
   `store_multi_file` (whole program). Domain, summaries and pairwise path are unchanged.

## Recommendations behind the scope

| question | recommendation |
|---|---|
| issue type | keep DEADLOCK; widen `DEADLOCK.md` to "two or more threads ... in a cycle" |
| K | 3; a four-lock cycle stays an FN (C11) |
| junctions | exact identities only; a may-alias ring stays an FN (C12) |
| cross-file, per-file mode | FN (the `lock_cycles_crossfile` pair); the whole-program mode finds it (`lock_cycle_1.c`) |
| Java, per-file mode | out of scope: the file peers are clang procedures only |
| suppression | drop a cycle if any participant is suppressed |
| landing | at K = 3 directly under the usual gates; no dark option |

Existing fixtures predicted to stay unchanged at K = 3 (by reading their lock graphs):
- `capability_identity.cpp`: its only three-step chain closes only by identifying two different
  objects with one wrapper's `this`, which strong junctions refuse.
- `conditional_release_guard.cpp`, `custom_guards.cpp`, `substitution.cpp`: only two-lock cycles,
  or gate-broken ones. In `custom_guards.cpp`, the m1 -> m3 step of the `ReturnedValue` class
  shares m1 with every m3 -> m2 step.

## The 8 expected rows, once the search lands

| row | fixture | today | expected |
|---|---|---|---|
| 1 | C1 `FN_cycle_a1_*` (globals) | silent | one cycle row, 3 traces |
| 2 | C2 `ThreeMembers::FN_*` (fields of one object) | silent | one cycle row |
| 3 | C3 `FN_helper_*` (step through a helper) | silent | one cycle row |
| 4 | C4 `pair_x4_*` (compiled out: `LOCK_CYCLES_TP_CONTROLS`) | would report | one inversion row, message unchanged |
| 5, 6 | C5 `p5/q5/r5` (compiled out) | would report the pair | the inversion row plus one cycle row |
| 7 | C10 `FN_reached_*` with two callers | silent | one cycle row, none for the callers |
| 8 | `lock_cycle_1.c` + `lock_cycle_2.c` (whole program) | silent | one cycle row |

Controls that stay silent: C6 (common outer lock), C7 (two steps share a gate), C8 (consistent
order), C9 (released before the next lock), C13 (try-lock step). FNs by design: C11, C12 and the
per-file cross-file cycle. When the search lands, define `LOCK_CYCLES_TP_CONTROLS` (or drop the
guard), rename each reporting FN_ participant to `_bad`, and record the goldens.

## Earlier prototype

Four commits ending at e5edbcc9849ba6f96d221ae71cd7cca5e4bcd190, on base
f4a361f01e43b63e6ced5f3c44334266bd099896 (24 files, +773/-1). Their verification:
- byte-identical output with K = 2;
- no new or lost row at K = 4 on 82 real translation units;
- no measurable cost.

They are kept as private artifacts:
- 1168199915857816: a `git format-patch` of the four commits. Use this.
- 2213029476765750: a git bundle. Its prerequisite commit is on no public ref.

They predate later rewrites of `starvation.ml`, so expect conflicts. In particular, the prototype's
search, key and report must go through today's `DeadlockMap`. Before reusing them, check:
- the junction test (strong vs index key vs may-alias);
- that the gate and thread tests run over every pair of participants;
- that edges on may-alias inversions are skipped;
- array/opaque locks at junctions;
- deterministic choices;
- the prototype's option, which item 7 replaces with a constant.
