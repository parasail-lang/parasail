# Conflict check policies in strict Ada (RM 9.10.1)

Plan of 2026-12-27. The text is that of the Ada 202Y AARM (Draft 5); the feature was added by
AI12-0267-1. The tests are `B9A1001` to `B9A1005` and `C9A1001`, with their objectives and a
list of problems in the wording (P1 to P5), in the ACATS_2Y repository. "Progress" at the end
says what has been done. It comes after `rm_9_5_nonblocking_plan.md`.

At the start, the pragma `Conflict_Check_Policy` is ignored, `Parallel_Calls` is only used for
procedural iterators, and an evident race in a parallel loop is accepted.

## 1. Design

**The pragma** is checked by the parser, like `Assertion_Policy`, and applies up to the end of
the declarative region. The parser puts the policy that holds into each parallel construct and
each task body, so that the semantic phase need not know about pragmas. As a configuration
pragma it applies to the units after it in the compilation. The default is
`(All_Parallel_Conflict_Checks, No_Tasking_Conflict_Checks)`.

**References.** The visitor of `PSC.Trees.Semantics.Globals` finds each object that is read or
updated, as a declared object and a path of components (`Data (1)`, `Stats.Count`). In a
parallel construct, or a task body, the references to objects declared outside of it are
collected in a list, with the statement they are in, and compared when the construct is
complete. An index in a path is static, a constant, or unknown; a loop parameter of the
parallel loop is an index that is different in each iteration (P1).

**Two references conflict** if one of them is an update, neither object is synchronized, and one
path is known to be the same as, or a part of, the other (6.4.1).

* `Known_Parallel`: an update in a parallel loop conflicts with itself, unless the path has the
  loop parameter as an index. In a parallel block, the references of each sequence are compared
  with those of the others. The exception for volatile objects (13/5 to 15/5) needs the
  synchronized objects that each thread refers to and updates; they are collected too.
* `All_Parallel`: each reference to a global variable is an error, unless it is synchronized, is
  passed to a subprogram with `Parallel_Calls`, or has the loop or chunk parameter as an index.
* `Known_Tasking`: the task bodies of one declarative region are compared with each other, and
  one of a task type with itself. A task that makes an entry call, accepts one, or calls
  anything that allows blocking or that uses a protected object might signal, so that nothing
  is reported for it (P4).
* `All_Tasking`: as `All_Parallel`, without the exceptions for indexes.

**Parallel_Calls** has to be static, and for a limited type the full type and its primitive
subprograms are checked.

## 2. What is not done

* The effect of calls on globals (P2), and checks in a subprogram with `Parallel_Calls` (P3):
  the wording has to be settled first.
* `Parallel_Calls` for access types and storage pools.
* (Chunk parameters came with the gaps of parallel loops; `B9A1005` passes.)

## 3. Steps, each with a commit

1. The pragma and the aspect `Parallel_Calls`. (`B9A1001`)
2. The policies for parallel constructs. (`B9A1002`, `B9A1003`, `C9A1001`)
3. The policies for tasks. (`B9A1004`)

After each step: the `Ada2Y` suite, the ACATS_2Y tests and a random sample.

## 4. Progress

**Step 1** is done. The parser checks the pragma and its place, and keeps the policies of the
regions around a construct, like those of `Assertion_Policy`; nothing uses them yet. For a type
with the aspect `Parallel_Calls` it makes a hidden function `T@Parallel`, as for `Nonblocking`,
and the semantic phase checks the primitive subprograms when it comes to that. For an access
type the aspect is only checked to be static.

**Step 2** is done. The parser records the policy, the start and the iterable name of each
parallel construct by its position (`Set_Policy`), so that no tree has a new component. The
visitor collects references for each construct around them, since a variable can be global to
the inner one only. The name in "for X of V loop" and the bounds of a loop are evaluated once,
and `A'Length` or `A'Last (2)` reads nothing.

* The default policy is a strict one: programs with parallel constructs that only read a global
  variable are illegal without the pragma. The message mentions the pragma.
* The index in `Data (N)` is not a loop parameter in the sense of 20/7 if the loop has a
  procedural iterator, so the default policy rejects that, too.
* An object designated by an access value is not checked, only the access value itself.
* A pragma in a package specification does not apply to the body or to subunits.
* The warnings about data races of ParaSail are not given in strict Ada any more; they did not
  know about protected objects.

**Step 3** is done. The body of a task is handled like a parallel construct. With
`Known_Tasking_Conflict_Checks` the references in a body are compared with themselves if there
can be several tasks of the type, and with those of the other tasks in the same declarative
region. Nothing is reported for a task with a call that might signal: of an entry or a protected
operation, or of any subprogram that allows blocking, which is the default.

* Conflicts between a task and the code of the subprogram around it are not reported.
* What a subprogram that a task calls does with global variables is not looked at (P2).
