# Finalization of the result in `F (X).C` (RM 7.6.1)

Plan of 2026-12-29, for item (B) of `ada_2022_gaps.md`. Not approved yet; section 6 has the questions.
How finalization works in general is in `ada_exceptions_and_finalization.md`.

If a function call or an aggregate is an operand of a call, or the initial value of an object, it is
finalized. If it is the prefix of a name, as in `F (X).C`, it never is. So a lock held by a
controlled component is not released, a reference count is never decremented, and a task in the
result is not awaited.

| Tests | Today | With the trial (section 2) |
|---|---|---|
| New: C761014, contexts | 56 checks fail | 13 fail: ranges of loops, extended return, conversions to a specific type; some of the 13 only follow from others |
| New: C761015, iteration, renaming, exceptions | 35 checks fail | one fails: `(1 \| 3 => F.C)` |
| New: C761016, tasks | 14 checks fail | tasks are not awaited; the rest passes |
| ACATS C761013, renaming | fails | passes |

The new tests and their objectives are in `Tests_RM_7_6_1` of ACATS_2Y. GNAT 15 passes all but the
subtests listed in F1 of the problems file there. About 140 more cases were compared with GNAT
in small programs; most behave as in GNAT with the trial.

## 1. The rules

* The master of the anonymous object is the innermost one that encloses the call: a statement, or an
  expression, a function call or a range that is not part of a simple statement (3/6, 13/3).
* So `if F (X).C then` finalizes the object before the first statement of the branch, and
  `for I in 1 .. F (X).C loop` before the first iteration.
* Each evaluation in an iterative context is a master (AI22-0040-1): the predicate of a quantified
  expression, and the component associations of an array.
* If a part of the object is renamed, it lives as long as the renaming. This includes
  `for E of F (X).C`.
* Tasks of the object are awaited first.

## 2. What there is to build on

Scopes do all of this already for operands of calls: `Start_Scope` and `Finish_Scope` around
statements, conditions and initial values, and `Register_Temp` for the object, also in compiled
code. Only the registration is missing. The place is `Selection_Action` in
`psc-trees-semantics-dynamic.adb`, where the prefix is evaluated.

A small trial did that, with `Is_New_Object`, `Copy_To_Variable` and `Register_Temp`, as
`Emit_Call` does for its operands. In a record with only one component (a "wrapper"), selecting it
does nothing at run time, so there `Is_New_Object` has to look through the selection. With
this trial the 59 tests of Ada2Y pass, and in directory C7 of the ACATS one more test passes and none
is lost. It has not been tried in compiled code.

| Alternative | |
|---|---|
| Register the prefix where it is evaluated, as in the trial | Small; most scopes are right already. Recommended |
| Rewrite `F (X).C` as a call of a hidden function with a parameter | No change for the code generator, but it copies the component, so renaming is wrong |
| Register the result in each function call, unless the caller takes it | One place, but it needs to know about every use that takes the object; far more risk |

## 3. Work

Each step is a commit, with its tests in `testsuite/Ada2Y/anonymous_objects`.

1. *Selection.* The trial, made complete, with records that have only one component. A check with
   compiled code (`compiled.py`) at the end of this step already, since the object needs a variable
   there.
2. *Scopes that are missing.* The range of a `for` loop; the object of an extended return statement;
   each choice of `(1 | 3 => F.C)`.
3. *Conversions of a class-wide result.* `T (F_Class (X)).C`, `Y : T := T (F_Class (X));` and
   `F_Class (X) in T1`: the conversion makes a copy, and one of the two objects is not
   finalized. A conversion that is a prefix or an operand should be a view, without a copy.
4. *Operands that are evaluated more than once* (question 1). `F (X).C in 1 .. 5` calls F twice, and
   a test with three choices calls it three times or more. This is wrong for all functions with side
   effects, not only here. If the operand contains a call, it becomes a renaming in a declare
   expression.
5. *`F (X)'Range`* (question 1). The parser replaces it by `F (X)'First .. F (X)'Last`, so it calls F
   twice as well.
6. *Tasks* (question 2). `Register_Temp` binds the new tasks to its scope, as `Register_Object` does.
   This is a small change in `psc-interpreter-finalization.adb`, to be agreed with the session that
   works on finalization.
7. The suites, a sample of the ACATS and all of ACATS_2Y; notes; the full ACATS and the check of
   compiled code at the end.

Step 1 is most of the benefit.

## 4. Found on the way

*Corrected already*, in a commit of its own: objects of an array type that is declared in a library
package were never adjusted or finalized, whatever the context (`Has_Controlled_Part` looked at
the enclosing type or at the parent type, but not at both).

*Not part of this plan*, now listed in `ada_2022_gaps.md`:

| Error | |
|---|---|
| Implicit dereference of a whole object or function result, `X := Ref_Obj;` or `X := G (O);` | Rejected. It works as a prefix, and for the indexing of containers |
| A use clause for a nested package that is named by means of another use clause, if both units are in the same file | Has no effect. The new ACATS tests avoid it |
| Objects allocated for a local access type | Finalized at the end of the program if the designated type is declared at library level. By 11/6 this is due when the master of the access type is left (C761002) |

## 5. Risks and what is left out

* *More calls of `Finalize`* in programs that ran without them. That is the purpose, but a wrong
  `Finalize`, or one that is called for a copy without `Adjust`, now shows.
* *`for C in F (X).Iterate`*: the container is finalized when `Iterate` returns, as today, because
  this function call is a master itself. So the cursors are of no use, and the program gets
  `Program_Error`. GNAT keeps the container until the end of the loop. See question 3.
* *Condition of a conditional expression* within a statement: its objects are finalized as soon
  as the condition is known, not at the end of the statement as the RM says. This is so today for
  operands of calls. Only a program that watches its finalization can see it. It remains so.
* *Speed.* There is no cost for types without controlled parts.
* *The files of the finalization work* are not touched, except for step 6.

## 6. Questions

1. Should steps 4 and 5 be part of this work? They are a separate error, but `Finalize` is called as
   often as the function is, so the results for membership tests and ranges are wrong without them.
   Recommended: yes.
2. Should tasks (step 6) be done now? Functions that return tasks are rare, and GNAT doesn't
   await them either. Recommended: yes, since it is small, if the other session agrees.
3. Should `for C in F (X).Iterate` follow the RM, or keep the container until the end of the loop as
   GNAT does? Recommended: the RM, as for class-wide invariants.
