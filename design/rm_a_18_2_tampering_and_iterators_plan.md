# `for C in F (X).Iterate`, and tampering with containers (RM A.18.2)

Plan of 2026-12-28, for the question that was left open in
`rm_7_6_1_finalization_of_prefixes_plan.md` (section 7). The user chose A with E on 2026-12-29.
All six steps were done on that day; section 8 says what was learned. This was item 9 of
`ada_2022_gaps.md`. The nested packages `Stable` (item 8) came later, see `rm_a_18_stable_containers_plan.md`.

## 1. The problem

    function F (X : Integer) return Vector;
    for C in F (X).Iterate loop ... Element (C) ... end loop;

`Iterate` returns an object with a copy of the access value `Container.Data`. Nothing tells the
container that such a copy exists. The function call `F (X).Iterate` is a master, so the
vector is finalized before the first iteration, and frees the data. The loop then fails with

    PROGRAM_ERROR dereference of an access value whose object has been freed

The same is true of lists and sets (tried), and by their source of maps and trees. The interpreter
detects the freed object reliably, so nothing is corrupted, but the message does not say what is wrong.

The temporary is only the visible case. The mark is missing for every container:

| In a loop `for C in V.Iterate` | RM | GNAT 15 | `a2xi` today |
|---|---|---|---|
| `V.Append (...)` | `Program_Error` | `Program_Error` | accepted |
| `V := ...` | `Program_Error` | `Program_Error` | accepted; the *next* iteration raises `Program_Error`, for the freed object |
| `V.Replace_Element (C, ...)` | allowed | allowed | allowed |
| `for C in F (X).Iterate` | `Program_Error`, see section 2 | works | `Program_Error`, for the freed object |

These are the cases that always work, today as well:

    for E of F (X) loop                                  -- the loop keeps the container
    declare V : Vector renames F (X); begin for C in V.Iterate loop

## 2. What the RM says

* Tampering with the cursors of the container is prohibited while the iterator object exists, and "the
  iterator object needs finalization" (A.18.2(230.2/5)).
* While it is prohibited for V, *the finalization of V* propagates `Program_Error`, as do the calls that
  tamper (introduction of A.18.2, before 91/5).
* So for `F (X).Iterate`: the iterator exists, the master of `F (X)` ends, its finalization raises
  `Program_Error`, and that is raised immediately after leaving the master (7.6.1(17.2/1)), before the
  first iteration.

This corrects section 7 of the other plan, which said that the loop is erroneous, and that an implementation
may therefore do what it likes. That would be so without the mark. With it the outcome is defined,
and it is the one the user described: `Program_Error` from `Finalize`. GNAT has the check in its
`Finalize`, but its loop keeps the temporary until the end, so the check never fails there.

## 3. Alternatives

### A. The iterator marks the container, and `Finalize` checks the mark

A count of "busy" iterators in the shared data: `Iterate` adds one, `Finalize` of the iterator subtracts
one. Operations that tamper, and `Finalize` of the container, raise `Program_Error` if it is not zero.

* `F (X).Iterate` raises `Program_Error` before the first iteration, by the letter of the RM.
* It also corrects the first two rows of the table, and provides `Tampering_With_Cursors_Prohibited`.
* A program that works with GNAT is rejected at run time.
* It needs the two corrections of section 4 first.

### B. The container and the iterator share the data

`Finalize` of the container does not free the data while an iterator exists; the iterator frees it.

* `F (X).Iterate` works, also if the iterator is kept in an object.
* It contradicts "the finalization of V propagates `Program_Error`" for every container, also a declared one.
  An iterator that outlives its container is a mistake that should be reported.
* The elements would be finalized later than the container.

### C. The loop keeps the container

`Expand_One_Loop` declares a hidden object for `F (X)`, as it does already for `for E of F (X)`:

    @Container : constant Vector := F (X);
    @Iterator  : ... := @Container.Iterate;

* `F (X).Iterate` works, as in GNAT, and the change is small and in one place.
* The container lives longer than the RM says. It can only be done for the containers of the
  language: with an iterator of the user the program could see the wrong order of `Finalize`.
* Only the loop is covered, not `I : ... renames F (X).Iterate`. Treating the parameter of `Iterate` as
  explicitly aliased (step 7 of the other plan) would cover that too.
* Alone it corrects nothing else in the table. With A it prevents the exception in this one case.

### D. Iterate over a stable view or copy

`Stable` helps in one of the two forms of loop only:

| Loop | Role of `Stable` |
|---|---|
| `for E of V` | The RM asks for it: `Iterator_View => Stable.Vector`, and 5.5.2(12/6) makes a view of V, not a copy, for the loop. It prohibits tampering once instead of for each element |
| `for C in V.Iterate` | None. `Iterator_View` does not apply, and C is a `Vectors.Cursor` that has to designate an element *of V*: with a copy `V.Replace_Element (C, ...)` would raise `Program_Error` or be lost |
| `for C in F (X).Iterate` | A copy would work, but the result of `F (X)` already is an object that nobody else can change. Keeping it (C) has the same effect without copying |

`Stable.Iterate` has the same problem with a temporary, `Stable.Copy (V).Iterate`, and the same answer.
So `Stable` should follow A, which it needs for its own mark, but it does not replace A.

### E. A warning at compile time

"The container is finalized before the loop starts; use `for ... of`, or rename the function result".
It is a small addition to A, for an iterator function of the language's containers that is called directly for
a function result.

## 4. What is wrong in the engine first

A prototype of A, as a package of a user, showed that the count never went down. Both errors are
older than this work, and concern all programs:

| Error | Effect here |
|---|---|
| An object whose declared type is `T'Class` for an *interface* T is never finalized if its type is controlled itself. (It is finalized if only a component is controlled) | `Iterate` returns `...Reversible_Iterator'Class`, an interface. After one loop the container would remain busy |
| `return R : T do ... end return;` in a function that returns `T'Class`: the object is copied, and the original finalized. For a limited type this is wrong; for others it is a needless `Adjust` and `Finalize` | An iterator that is returned like that is finalized before the loop. `return T'(...)` is right |

With an iterator function that uses `return T'(...)`, as our library does, the prototype raised `Program_Error` for the temporary at the right
place, and the loop over a container that is kept worked.

A third error was found, but the containers do not need it: `for C in Fun (X)` is rejected if Fun
returns a specific type `new Limited_Controlled and Forward_Iterator`, with the interface not as the parent.

## 5. Recommendation

**A, with E.** A is what the RM says and it is needed in any case for items 8 and 9. E tells the
author what to write instead, before the program runs. C is possible on top of A at any time, if programs
written for GNAT should run unchanged; it is left out because it gives up the `Program_Error` that the
RM asks for. B is not recommended.

## 6. Work, for A and E

Each step is a commit, with tests.

1. *The first two errors of section 4*, with tests that have nothing to do with containers, also in compiled
   code. This is the only step that changes the code generator.
2. *A shared unit* `Ada.Containers.Tampering` (not in the RM, like `Chunked_Iterators`): the counts for
   cursors and for elements, the checks, and a limited controlled type that holds a mark. The counts
   have to be atomic, since several tasks may read the same container.
3. *Vectors.* `Iterate`, the procedures with a `Process` parameter, all operations that tamper, assignment,
   `Finalize`, and the two functions `Tampering_With_..._Prohibited`. `Chunked_Iterators.Splitter`
   becomes controlled, and can then also free its array of chunks.
4. *The other containers*: lists; maps and sets, hashed and ordered; trees.
5. *Tampering with elements by `Reference`*: the reference types become controlled. This costs time for
   each `V (I) := ...`, and should be measured first.
6. *The warning.*

`Stable` (item 8) with `Iterator_View` has its own plan, `rm_a_18_stable_containers_plan.md`.

Points to watch:

* `Finalize` of a container that is busy still has to finalize the elements, but the record with the
  counts must remain until the last iterator is gone, or that iterator would change a freed object.
* An empty container has no data (`Data = null`), so there is nowhere to count. Either it gets its data when
  it is first marked, which an `in` parameter does not allow, or it always has data. Until then,
  `Append` in the presence of an iterator over an empty vector would not be detected.
* The message should name tampering. An exception of a `Finalize` is replaced by "Finalize
  raised an exception" today.

*Tests.* In the ACATS, 45 tests mention tampering. Most do not compile yet for other
reasons (bounded containers, `Generic_Keys`, `Constant_Reference` in prefixed notation), so they
will show little at first; CXAI032 fails only because the check is missing. New tests are needed for
`F (X).Iterate`, all ways to leave a loop, nested and parallel loops, and an iterator that is declared.

## 7. Decision

Should `for C in F (X).Iterate` raise `Program_Error` with a warning at compile time (A with E, recommended), or
work as with GNAT (A with C)? Steps 1 to 5 are the same for both.

*Answer of the user, 2026-12-29:* `Program_Error` with a warning, so A with E, by the steps of section 6.

## 8. State, and what was learned

All six steps are done (2026-12-29).

*Step 1.* Two more errors came up: a loop over an iterator that has a name copied the iterator and
finalized the copy once too often, and `return;` inside an extended return of a class-wide function lost
the result. An iterator type may now also have the interface as a progenitor.

*Step 2.* `Ada.Containers.Tampering` holds two counts, `Cursors` (those that prohibit only tampering with
cursors) and `Elements` (those that prohibit tampering with elements, and so with cursors as well). They are part of the record that is
allocated for the container, never of the container itself. In support of it, the attribute
`Definite` (RM 12.5.1 (22)) is new.

*Step 3, vectors,* and rules for the others:

* **Definite elements.** Since Ada 2022, `Tampering_With_Elements_Prohibited` is always False for the
  definite containers, because an element can be replaced in its place. The definite and indefinite containers
  are one generic unit here, so this depends on `Element_Type'Definite`: `Replace_Element`, `Swap` and
  `Sort` normally exchange pointers, but assign to the elements in their places while there is
  a reference. An `Indefinite_...` container of a definite type therefore behaves like the
  definite one, which is more liberal than the RM.
* **A busy container that is finalized** stays as it is, as the RM asks ("leaving V unmodified"), and
  `Program_Error` is raised. (The first version emptied it, as GNAT does for vectors. That could free an
  element that a procedure given to `Query_Element` still uses.) After a failed assignment the
  target has its old value. For a temporary, as in `F (X).Iterate`, the elements are finalized later, with the
  collection of the access type of the instance.
* **An empty container** gets its data when it is first marked by an iterator function. The container is an `in`
  parameter, so its access value is changed through an unchecked conversion (`"#same_word"`).
* The check comes before everything else, also if the operation would do nothing, such as `Append` with
  `Count => 0`, or if a cursor is wrong (RM A.18.2 (97.1/5)). GNAT is not consistent here.
* `Generic_Sorting.Merge` checks the cursors of both vectors.
* The bounded errors for actual subprograms such as `"="` that tamper with the container (RM A.18.2 (239/2)) are
  not detected.
* Cost: starting a loop takes 0.08 ms more in the debugging build of the interpreter; reading and writing
  elements takes the same time as before.

*Step 4, the other containers:*

* Maps and sets have their counts in the tables that they share (`Hash_Tables`, `Ordered_Trees`).
* For sets, tampering with elements is the same as tampering with cursors, and there is no
  function `Tampering_With_Elements_Prohibited`; `Replace` and `Replace_Element` tamper with cursors.
* `Swap_Links` of lists checks the cursors, following RM A.18.3 (64/5); its precondition mentions only the
  elements.
* GNAT 15 has no check in `Copy_Subtree`, nor in `Include`, `Exclude` and `Replace` of ordered containers if
  nothing is inserted or deleted, and allows `for C in F (X).Iterate`. The RM asks for these checks.

*Step 5, references.* `Reference_Type` and `Constant_Reference_Type` have a component `Mark` of the type
`Tampering.Reference_Mark`, which is controlled and not limited, since references can be copied.

CPU time of the debugging build of the interpreter for 30,000 elements of a vector (without the start
of the program):

| | before | first version | now |
|---|---|---|---|
| `S := S + V (I)` | 1.0 s | 4 to 5 times as long | 2.0 s |
| `for E of V` | 0.9 s | 4 to 5 times as long | 1.9 s to 2.5 s |

So an access takes about 0.07 ms rather than 0.03 ms. The finalization as such costs nearly nothing. What
helped was one atomic operation per mark rather than two, and using the compare-and-exchange operation directly
instead of calling `Atomic_Add`. `V.Element (I)` and `V.Replace_Element (I, X)` are not affected.

* `V.Append (V (1))` raises `Program_Error`, as with GNAT, since the reference exists until the end of the
  statement. `V.Append (V.Element (1))` is right. `if V (1) > 0 then V.Append (X);` is allowed.
* A reference in GNAT 15 prohibits only tampering with cursors. The RM asks for elements as well
  (A.18.2 (147.7/5, 147.10/3)), so `for E of L loop L.Replace_Element (...);` with indefinite elements
  raises `Program_Error` here.

*Step 6, the warning* (`Check_Iterated_Container` in `psc-trees-semantics-strict_ada.adb`): for a loop
`for C in ...`, if the iterator function comes from `Ada.Containers` and the container is a temporary:

    The container is finalized before the loop starts, so Program_Error is raised; use "for ... of", or
    declare a renaming of the container before the loop

* A temporary is a function result, an aggregate, a qualified expression or a conversion of one of these, or a
  component of one. `F (X).Iterate`, `Iterate (F (X))`, `F (X).Items.Iterate` and `Vector'([1, 2]).Iterate` get the
  warning. A function result of an access or reference type does not count.
* `Iterate_Subtree (First_Child (P))` has no warning: only the cursor is a temporary. If the cursor belongs to a
  temporary tree, as in `Iterate_Subtree (F (X).Root)`, the exception comes without a warning.
* There is no warning for iterator functions of the user, nor for the declaration of an iterator object,
  `I : ... := F (X).Iterate;`, which raises `Program_Error` as well.
* The warning does not change the exit status. Tests: `testsuite/Ada2Y/iterator_warnings`.
