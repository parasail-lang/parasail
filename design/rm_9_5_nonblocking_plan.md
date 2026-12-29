# The aspect Nonblocking in strict Ada (RM 9.5)

Plan of 2026-12-27. The text is that of the Ada 202Y AARM (Draft 5); the feature was added by
AI12-0064-2. The tests are `B950003` to `B950007`, `C950002`, `B3A2020` and `B460007`, with
their objectives and a list of problems in the wording (N1 to N4), in the ACATS_2Y repository.
"Progress" at the end says what has been done.

At the start, the aspect is accepted everywhere and ignored. It has no effect when a program
runs, so all of the work is in the parser and the semantic phase.

## 1. Design

`PSC.Trees.Semantics.Globals` has a visitor that goes over the resolved body of a subprogram,
entry or task, and sees every call: of operators, in default values, of generic actuals and
through access values. Nonblocking needs the same calls, so it becomes a second question that
the visitor asks. The context of the visitor gets a component that says whether the text is a
nonblocking region, and why (the name of the unit, or "a parallel construct").

**The aspect of an entity** is found as for `Global` (`Set_For`):

* its own value; for the operations of a protected unit, that of the unit; for an entry, False;
* for an overriding subprogram without a value, that of the overridden one;
* else that of the innermost enclosing program unit; for a library unit, True if it is pure.
* An operation that the translation has added (`A2X.*`, predefined operators, names with `@`)
  is nonblocking, with the exception of those below.

**Statements that block** are calls of operations in `A2X.Core.Tasking` after the translation:
`Delay_For` and its relatives, `Begin_Select`, `Abort_Task`, entry calls, and the creation of
tasks (`New_Master` in a declarative part, and allocators and objects whose type has a task).

**Generic units.** In a generic body, a call of a formal subprogram is never reported. A call of
an operation of an instance is judged by its own aspect and by those of the actual subprograms
and types it uses (`Use_Formal`), as for `Global`.

**Types.** The aspect of a type is kept with its declaration. It matters for the rules in
9.5(53/5) to 9.5(61/5), and for the actual types of an instance.

## 2. What is not done

* Implicit calls of `Finalize`, `Adjust` and `Initialize` in a nonblocking region (N3): nearly
  every controlled type would be rejected there, and the text doesn't show the call.
* 9.5(57/5) (storage pools), 9.5(62/5) to 9.5(66/5) (predefined equality), 9.5(70/5), 9.5(71/5).
* The aspect `Dispatching` (H.7.1), which is ignored for `Global` as well.
* `B950007` needs task and protected types that implement interfaces, which are not supported.

## 3. Steps, each with a commit

1. The aspect is kept and its value and place are checked; nonblocking program units: statements,
   calls, defaults from the enclosing units. (`B950003`, `B950004`)
2. `'Access`, conversions; overriding; types; instances. (`B3A2020`, `B460007`, `B950005`)
3. The run-time library: the aspect as in the RM. (`C950002`)
4. Parallel constructs. (`B950006`)

After each step: the `Ada2Y` suite, the ACATS_2Y tests and a random sample.

## 4. Risks

* False errors are worse than missed ones. Nothing is checked unless a unit of the user has the
  aspect, or there is a parallel construct. The implicit default for a pure package is used for
  its callers; its own bodies are checked only if the aspect is given.
* A parallel construct can call nothing that isn't declared nonblocking, so programs that were
  accepted so far are rejected after step 4, among them tests of ours. That is what the RM says,
  and the message has to say what to do about it.

## 5. Progress

**Step 1** is done. What was learned:

* The parser makes a hidden function `T@Blocking` for a type or subtype `T` with the aspect; it is
  never called. It holds the aspect, and carries the checks of 9.5(53/5) and 9.5(56/5).
* The analyzer represents a package within a subprogram by an empty module, which had lost the
  aspects. So `Global` for such a package had no effect either; both work now.
* A child unit doesn't inherit the default of its parent. This was wrong for `Global` too.
* A call through a *parameter* of a named access-to-subprogram type was taken for a call of an
  operation declared in the enclosing subprogram, and never reported. Fixed for `Global` as well.
* `C950002` fails until step 3, since the run-time library doesn't have the aspects yet.

**Step 2** is done: overriding (9.5(54/5)), the components, defaults and controlling operations
of nonblocking types (59/5 to 61/5), formal types and subprograms (68/5, 69/5), `P'Access` and
conversions of access-to-subprogram types.

* The rules for predicates (53/5) work through the function made for the predicate, which gets
  the aspect of the subtype.
* Within a generic unit, nothing is reported because of a formal type or subprogram without the
  aspect; the actual one decides.
* `B3A2020` has one extra error: `'Access` of a protected operation isn't supported at all, for
  an object of a type or a single one. This is a gap of its own.

**Step 3** is done: the units in `lib/ada_rts` have the aspect as in the RM, also those that only
exist in the "Indefinite", "Wide" or function form.

* An instance takes the default from the place of the *generic* unit, not from its own
  (9.5(23/5)): `Generic_Bounded_Length` is nonblocking since `Ada.Strings.Bounded` is. The same
  is done for `Global` in the library.
* `First`, `Next` and so on of `Ada.Iterator_Interfaces`, which has `Nonblocking => False`, are not
  reported: each loop over a container would be illegal otherwise. See N5 in the problems.
* An operation of a container without `Use_Formal` counts as using all formal subprograms, so
  `V.Append (X)` might block if the function given for `"="` does.
* `Sem_Error` with a tree replaces the message by "... is not visible" if the tree has a name that
  was looked up in vain at first, as `Append` in `V.Append`. The messages of these checks are now
  given with a position only.

**Step 4** is done. A parallel loop or block turns on the checks for a program that doesn't use the
aspect anywhere else. A parallel loop with a procedural iterator is a call with the body as a
parameter; both the body and the call are in the parallel construct, so the iterator procedure
has to be nonblocking. The message says that the aspect is needed. `B950007` still waits for
synchronized interfaces.
* `B950007` passes since synchronized interfaces are supported; see `rm_3_9_4_synchronized_interfaces_plan.md`, step 9.
