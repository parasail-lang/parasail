# Parallel loops in strict Ada (RM 5.5 and 5.5.2): the gaps

Plan of 2026-12-27. The tests are in `Tests_RM_5_5` of the ACATS_2Y repository:
C550002, C552003 and B550001. `B9A1005` of `Tests_RM_9_10_1` needs step 1 as well.
Reductions (`rm_4_5_10_reductions_plan.md`) are built on this, so it is done first.

## 1. What there is

* `parallel for I in Low .. High loop` and `parallel for X of A loop` run each iteration in
  a pico-thread. `exit`, `return` and exceptions leave the loop correctly.
* A chunk specification is parsed and dropped: the chunk parameter is not visible, and
  `parallel (0)` raises no exception.
* `parallel for X of M` for an array with two dimensions is an error ("May not specify
  direction of iteration twice"); it was found only now. `reverse` gives the same message,
  where it is right to reject it.
* Loops over containers and iterators are accepted and run sequentially.
  `Ada.Iterator_Interfaces` has no `Parallel_Iterator`.
* ParaSail has chunked loops (`For_Loop_Construct.Make`), made with `Split` and `index_set`
  of the ParaSail containers. Strict Ada arrays do not fit: bounds of enumeration types,
  several dimensions, `Program_Error` for no chunks.

## 2. Loops with a chunk specification

`Strict_Ada.Expand_Loop` makes from

    parallel (C in R) for I in D when F loop S; end loop;

the equivalent of

    N@ : constant Integer := <number of values of R>;   -- Program_Error if N@ <= 0
    L@ : constant Integer := <number of values of D>;
    parallel for K@ in 0 .. Integer'Min (N@, L@) - 1 loop
       C : constant R := R'Val (R'Pos (R'First) + K@);
       for I in <D'First + start of K@> .. <D'First + start of K@ + 1 - 1> when F loop
          S;
       end loop;
    end loop;

with the start of chunk K = `K * (L / N) + Integer'Min (K, L mod N)`, which does not
overflow. The sizes differ by at most one.

* An array `X of A`, with any number of dimensions, is done with the position of a component in
  the canonical order, as `Expand_Matrix_Loop` does now for sequential loops.
* An `exit` without a name in S would leave only the inner loop. So the outer loop gets a
  label, and such statements get its name.
* Without a chunk specification nothing changes for ranges and arrays with one dimension.

## 3. Containers and iterators

`Parallel_Iterator` and `Parallel_Reversible_Iterator` are added to
`Ada.Iterator_Interfaces`, and the iterators of the predefined containers are derived from
them. The loop becomes

    It@ : <class of the iterator> := <iterator>;
    It@.Split_Into_Chunks (Max);
    parallel for K@ in 1 .. It@.Chunk_Count loop
       Cur@ := It@.First (K@);
       while Has_Element (Cur@) loop ... Cur@ := It@.Next (Cur@, K@); end loop;
    end loop;

* How do the containers split? `Vectors` by index. The others walk over their elements once in
  `Split_Into_Chunks` and note the first cursor of each chunk. That costs a sequential pass,
  but needs no knowledge about the nodes, and it pays off if the body of the loop is not trivial.
* The maximum number of chunks without a chunk specification: a constant, 8.
* A parallel loop over an iterator that is not a parallel one is an error by 5.5.2(4/5).
  Programs that were accepted until now can be hit by this.

## 4. Conflict checks (9.10.1)

`Has_Loop_Param` has to accept the chunk parameter as an index, 9.10.1(20/7). The rules look at
source positions, so the expansion does not matter to them.

## 5. Steps

1. Chunk specifications for discrete ranges and arrays, matrices: C550002, C552003 A and B,
   B9A1005.
2. Parallel iterators and the containers: C552003 C and D.
3. The rules: B550001. Regression tests in `testsuite/Ada2Y/parallel_loops` and
   `parallel_loop_errors` (they grow with each step).

## 6. Progress

**Step 1** (2026-12-27). C550002 passes, B9A1005 is exact. As planned, with these details:

* `Expand_Chunks` is applied after the expansion of a loop over an array into one over the positions of
  the components, so it only knows discrete ranges. Three small functions of
  `A2X.Core.Parallel_Loops` (in `aaa.a2i`) compute the chunks.
* The type of the range is needed for `'Pos` and `'Val` (`Bound_Type`). If it cannot be told
  without overload resolution, as for two overloaded enumeration literals, there is one chunk.
* Every unnamed `exit` of a parallel loop now gets the name of the loop, in the parser.
* `parallel (N) do`: N is checked, and has no other effect.
* My first tests called `Report.Failed` within the loops. The rules of 9.5 forbid that, as it might
  block, and a2xi said so.

**Step 2** (2026-12-27). C552003 passes.

* `Ada.Iterator_Interfaces` has the two parallel interfaces. A new unit,
  `Ada.Containers.Chunked_Iterators`, not in the RM, has the operations that the iterators of all
  containers share. Splitting goes through the elements twice, except for vectors.
* `Iterate (Container, Start)` returns a `Reversible_Iterator`, as in the RM, so a parallel loop
  can't use it. The two functions `Iterate` differ in their result type now, so the expansion has to
  choose by the number of parameters (`For_Call`).
* A container loop without a chunk specification asks for at most 8 chunks.
* `First`, `Next` and so on of an iterator are exempt from the rules about blocking, as before, and
  now also as regards the actual subprograms of the instance. An overriding of them does not inherit
  that they are nonblocking.
* Two existing gaps showed up. Class-wide preconditions were not inherited, so the containers'
  iterators check themselves that they are split. Operations that an interface inherits from its
  second progenitor were not found for a class-wide object, so `Parallel_Reversible_Iterator`
  repeats `Last` and `Previous`. Both gaps are closed since 2026-12-29; the library was left as it is.

**Step 3** (2026-12-27). B550001 is exact.

* The errors found while a loop is expanded are legality errors now, so that the others in the same
  file are reported in the same run.
* The parser reports `reverse` in a parallel loop, and ignores it.
* `T'Val (X)` was not accepted for an X of a modular type, with or without a loop. Now it is, and an
  X that is a real number or a character literal gets a message of its own.
* A chunk specification with a variable of a non-discrete type is reported as a wrong operand of
  `'Val`, which is less clear.

**Results**: see the end of `rm_4_5_10_reductions_plan.md`; one full ACATS run
covers both plans.
