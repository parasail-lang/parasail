# Reduction expressions in strict Ada (RM 4.5.10)

Plan of 2026-12-27. The tests are in `Tests_RM_4_5_10` of the ACATS_2Y repository: C45A001 to
C45A004 and B45A001. ACATS 4.2 has none. It uses `rm_5_5_parallel_loops_plan.md`.

## 1. What there is

`'Reduce` becomes a map-reduce expression of ParaSail, `(for I in R => Reducer (<Init>, E))`.

| Works | Fails |
|---|---|
| Ranges, arrays with one dimension, filters | Containers, arrays with several dimensions |
| Operators, functions and `T'Min` as reducers | Procedures as reducers |
| Accumulator and value of different types | Named notation (AI22-0081-1) |
| | `parallel` in a value sequence, `'Parallel_Reduce` |

Errors are reported as "use of Put_Line not resolved", without a reason. A result of
another length is accepted for a String accumulator, where 4.5.10(24.a/6) wants
Constraint_Error, as GNAT does.

## 2. Alternatives

| | Alternative | For | Against |
|---|---|---|---|
| A | Extend the map-reduce expression of the engine | One instruction for all languages | Touches `dynamic.adb` (the finalization work) and the compiler; procedures, matrices and containers do not fit |
| B | Make a declare expression with an accumulator and a loop | Only the front end; all kinds of loops work at once; parallel loops as well | The type of the accumulator must be known |

Recommended: B, as was done for delta and container aggregates:

    (declare
        A@1 : Accum_Type := Init;
        for X of C when F loop A@1 := Reducer (A@1, E); end loop;
     begin A@1)

and for a parallel reduction with N chunks

    (declare
        A@1 : Accum_Type := Init;
        T@1 : array (1 .. N) of Accum_Type;
        U@1 : array (1 .. N) of Boolean := (others => False);
        parallel (K@ in 1 .. N) for X of C when F loop
           if U@1 (K@) then T@1 (K@) := Reducer (T@1 (K@), E);
           else T@1 (K@) := E; U@1 (K@) := True; end if;
        end loop;
        for K@ in 1 .. N loop
           if U@1 (K@) then A@1 := Reducer (A@1, T@1 (K@)); end if;
        end loop;
     begin A@1)

An indefinite type cannot be the component type of T@1. Then N = 1 is used, that is, the
sequential form: the maximum number of chunks is up to the implementation. For an
associative reducer the result is the same.

## 3. The type of the accumulator

By 4.5.10(8/5) the expected type is a single type, so the context gives it. Programs do not
always keep to this (nor does the RM: problem P1): `A'Reduce ("+", 0)'Image`, or
`if A'Reduce ("+", 0) = 10`. a2xi accepts the second one today. So:

* If the expected type is known, use it.
* If not, find the candidates: the type of the first parameter of each reducer with that
  name that fits; for an operator symbol, the type of the values, or that of the initial value.

The accumulator has the *subtype* of the first parameter of the reducer, for the checks of
AI22-0011-1, and the values get a conversion to that of the second one. For a predefined
operator these are the base types.

## 4. Rules to check

| Rule | Paragraph | Where |
|---|---|---|
| No `use`, `reverse` or chunk parameter in a value sequence | 4.5.10(6/5, 7/5) | parser |
| Two parameters, their names | 4.5.10(5/6) | expansion |
| The prefix is an array or iterable container | 4.5.10(31/5) | expansion |
| Profile of the reducer | 4.5.10(11/5 to 13/6) | expansion |
| Statically matching subtypes if parallel | 4.5.10(17/6, 18/6) | expansion |
| Limited types | 4.5.10(8/5) | not tracked by the engine |

## 5. Steps

1. The sequential form for everything, with the type from the context or the candidates:
   C45A001, C45A003 A and B, C45A004.
2. The parallel form, with the grammar: C45A002, C45A003 C and D. Conflict checks and
   Nonblocking apply to parallel reductions too (9.5(82/5), 9.10.1).
3. The rules and messages: B45A001.
4. Tests in `testsuite/Ada2Y/reductions` and `reduction_errors`, the suites, the full ACATS,
   the notes.

## 6. Risks

* Compiled code: the compiler has to cope with declare expressions that contain parallel
  loops. This will be looked at together with finalization.
* Speed: a loop instead of one instruction. To be measured with 1 million elements.

## 7. Progress

**Step 1** (2026-12-27). C45A001, C45A004 and the sequential part of C45A003 pass.

* `X'Reduce (...)` is turned into a container aggregate with the marker `@Reduce`, because an
  aggregate has the machinery to try the types that the context wants. `Expand_Reduction` makes the
  declare expression for one of them.
* If the context has no type, `Reduction_Types` proposes some: that of the first parameter of each
  subprogram with the name of the reducer; for an operator, those of the elements and of the initial
  value.
* The accumulator has the subtype of the first parameter, and the call of the reducer checks the
  values, so no conversions are needed.
* The speed is the same as before: 1 million elements take 7.8 s, and the equivalent loop 7.9 s
  (interpreter without optimization).
* An older bug: a loop in the default value of a parameter failed if two calls used the default
  ("Fix_Up_Exits found uninitialized location"). It affected container aggregates too. The fix is
  in `dynamic.adb`.

**Step 2** (2026-12-27). C45A002 and C45A003 pass.

* `[parallel for ...]` is an alternative of an association in the grammar. The
  parser also changes `X'Parallel_Reduce` to
  `[parallel for E of X => E]'Reduce`, which RM 4.5.10(32) gives as its meaning.
* `Expand_Reduction` makes an array of partial results, one for each chunk, with
  a flag that tells whether the chunk has had a value. The first value of a chunk
  starts its partial result, so the initial value is used only once. The partial
  results are combined in the order of the chunks. The loop is a parallel loop
  with a chunk parameter (5.5), so the checks for conflicts and blocking apply
  to it without further work.
* If the accumulator cannot be a component of an array (it is class-wide, or an
  unconstrained array or discriminated type), then the reduction is sequential.
* The declarations get new names each time. Two reductions in one procedure, or
  in two instances of one generic unit, had types with the same names, and the
  second one got the type descriptor of the first.
* The number of chunks is a variable and not a constant: a call of `Max_Chunks`
  with a literal was evaluated before the program started, where nothing could
  handle the exception.

Bugs found on the way, in other features:

* Conflict checks: `for X of A` with chunks was reported as a conflict, and
  `C (I)` counted as an update of a container with `Variable_Indexing` even if
  the element was only read.
* `for X of A (L .. H)`: `X` was not a variable, and with chunks the bounds were
  evaluated for each element. It is now a loop over the indexes.
* `[...]'Reduce ("+", 1 + 2)` had no candidate for its type (step 1).
* `psc-trees-semantics-dynamic.adb`: a parallel loop in an operand of a call
  failed an assertion. A declare expression now has its own state of the master,
  and `Call_Is_Slow` gives the same answer in both passes: in strict Ada it
  counted calls as slow only when code was generated.

C45A002 called subprograms without the aspect `Nonblocking`, and C45A003 used
`Big (C)` for a global vector, which the default policy does not allow. The tests
were wrong and have been corrected.

**Step 3** (2026-12-27). 22 of the 23 errors in B45A001 are reported, with no
other messages on correct lines.

* `Reduction_Problem` checks what does not depend on the type of the
  accumulator: the parameters, `use` and `reverse` in a value sequence, the
  prefix, and whether the reducer is a subprogram with a suitable profile
  (`Has_Reducer_Profile`). `Visit_Reducers` ignores the subprograms that do not
  have such a profile, so another one with the same name can still be chosen.
* For a parallel reduction `Statically_Match` compares the subtypes of the two
  parameters. It only says "no" if the types or their predicates differ, or the
  static bounds do; bounds that are not static are not compared with others that
  are not static.
* A reduction that cannot be resolved was tried again as an indexing, which led
  to an internal error (a tag check). It is not tried any more.
* The reason why a reduction does not fit is now shown when it is an operand.
* Not reported: the limited type of the accumulator (line 177). The parser does
  not pass on that a type is limited, because the engine would then pass small
  objects by value (see `Is_Limited => False` in `ada_strict.y`). The expansion
  assigns the accumulator, so this waits until limited types are tracked.
* One mistake is often followed by "does not resolve to ..." and "Cannot resolve
  type" for the same place.

B45A001 was wrong in two respects and has been corrected: the reducers that are
called in parallel need the aspect `Nonblocking`, and the mark for the chunk
count 2.0 covered only the first line of an expression that has two. (GNAT cannot
confirm this part of the test, since it does not know the parallel form.)

**Step 4.** `testsuite/Ada2Y/reductions` has the correct programs and
`reduction_errors` those with mistakes.

**Results** (2026-12-27). The full ACATS (2600 C-tests and others, 1459
B-tests), run for both this plan and `rm_5_5_parallel_loops_plan.md`, shows no
regression against the run after Nonblocking and conflict checks. Six C-tests
differed under load. Run alone, C650B01, C650B02, C761007 and C954010 pass each
time; C93005C and C954015 pass sometimes, with the older interpreter too. The
B-tests report the same errors. Compiled code gives the same results (checked on
2026-12-28).

The six language suites were run after merging step 5 of the finalization plan
(1597db0). Ada2Y passes completely, and the other failures are the known ones and
some that depend on timing. `Ada202x/language` hung once in `derived_variants`
after "Large object has null region chunk", an old and rare fault: it is in the
logs of the earlier full ACATS runs as well, and 2880 repetitions under load, with
three interpreters, did not show it again. A hung test stops the whole suite,
since `runtests.sh` has no time limit.
