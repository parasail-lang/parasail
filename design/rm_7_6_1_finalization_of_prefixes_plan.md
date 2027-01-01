# Finalization of the result in `F (X).C` (RM 7.6.1)

Plan of 2026-12-28, see `ada_2022_gaps.md`. Steps 1 to 5 were
done on the same day (section 8); 6 and 7 are open and await the user's decision. Question 3 has its own plan now,
`rm_a_18_2_tampering_and_iterators_plan.md`.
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
is lost. (Section 8 has the results in compiled code.)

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
7. *Explicitly aliased parameters.* `W (F (X))`, where the parameter of the function W is explicitly
   aliased: the object of `F (X)` has to live as long as the result of W (13/3, 13.f). Today it is
   finalized when W returns, also if the result is renamed or is the iterator of a loop. See
   section 7.
8. The suites, a sample of the ACATS and all of ACATS_2Y; notes; the full ACATS and the check of
   compiled code at the end.

Step 1 is most of the benefit.

## 4. Found on the way

*Corrected already*, in a commit of its own: objects of an array type that is declared in a library
package were never adjusted or finalized, whatever the context (`Has_Controlled_Part` looked at
the enclosing type or at the parent type, but not at both).

*Not part of this plan*, now listed in `ada_2022_gaps.md`:

| Error | |
|---|---|
| Implicit dereference of a whole object or function result, `X := Ref_Obj;` or `X := G (O);` | Was rejected; corrected with step 5 of `rm_a_15_missing_library_units_plan.md` |
| A use clause for a nested package that is named by means of another use clause, if both units are in the same file | Has no effect. The new ACATS tests avoid it |
| Objects allocated for a local access type | Finalized at the end of the program if the designated type is declared at library level. By 11/6 this is due when the master of the access type is left (C761002) |

## 5. Risks and what is left out

* *More calls of `Finalize`* in programs that ran without them. That is the purpose, but a wrong
  `Finalize`, or one that is called for a copy without `Adjust`, now shows.
* *`for C in F (X).Iterate`*: see section 7.
* *Condition of a conditional expression* within a statement: its objects are finalized as soon
  as the condition is known, not at the end of the statement as the RM says. This is so today for
  operands of calls. Only a program that watches its finalization can see it. It remains so.
* *Speed.* There is no cost for types without controlled parts.
* *The files of the finalization work* are not touched, except for step 6.

## 6. Questions

1. Should steps 4 and 5 be part of this work? *Answer of the user (2026-12-29):* yes, it is important
   that the expression of a membership test is evaluated only once.
2. Should tasks (step 6) be done now? *Answer:* yes, if it is straightforward.
3. Should `for C in F (X).Iterate` follow the RM, or keep the container until the end of the loop as
   GNAT does? *Decided on 2026-12-29:* it follows the RM, `Program_Error`, with a warning at compile time; see
   `rm_a_18_2_tampering_and_iterators_plan.md`. Before that, the user agreed that the call of `Iterate` is a master, and asked for an example
   that shows what the programmer did to deserve `Program_Error`. It is in section 7.

## 7. The example for question 3

The result of the iterator function has to refer to the container somehow:

    type Walker (Over : not null access constant List) is
      limited new Iters.Forward_Iterator with null record;

    function Walk (L : ... List) return Walker is
    begin
       return (Over => ...);
    end Walk;

    for C in Walk (F (X)) loop

| Parameter | `Over =>` | RM | GNAT 15 | `a2xi` today |
|---|---|---|---|---|
| `L : List` | `L'Access` | illegal: the result would outlive the parameter | rejected | accepted, which is an error |
| `L : aliased List` | `L'Access` | legal, and `F (X)` lives until the end of the loop (7.6.1(13/3), 13.f) | right | **wrong**: finalized before the loop |
| `L : List` | `L'Unchecked_Access` | `F (X)` is finalized when `Walk` returns; the iterator dangles | kept until the end | finalized before the loop |

So without `Unchecked_Access` the language lets the author of `Walk` do it only in the way that works,
and there we have an error (step 7). In the third case the author of `Walk` deserves
`Program_Error`.

The containers of the language are the third case, but there the client is not to blame.
`Iterate (Container : in Vector)` has a plain parameter, and its implementation needs something
like `Unchecked_Access` (`Unrestricted_Access` in GNAT; here the iterator shares the data of the vector).
By the letter, the vector `F (X)` is finalized before the first iteration. A client who writes
`for C in F.Iterate loop` can't see that, and `for E of F loop` works.

This section used to recommend keeping the container, since the loop would be erroneous. That is not so if
the iterator marks the container, as A.18.2 requires: then its finalization raises `Program_Error`. The
alternatives are in `rm_a_18_2_tampering_and_iterators_plan.md`.

## 8. State

| Step | Commit | Remarks |
|---|---|---|
| 1 Selection | dcb8ffe | |
| 2 Scopes | cc191e3, 206e5c3 | GNAT 15 finalizes some of these objects later than the RM says |
| 3 Conversions | c48cbb0 | also the operand of a tag test |
| 4 Memberships | be22c38 | the operand is renamed in a declare expression |
| 5 `'Range` | 3c0c23b | loops, memberships, slices, choices of array aggregates; GNAT 15 calls the function twice in some of them |
| 6 Tasks | 2027-01-01 | `Tasking.Bind_Parts`, called for `Register_Temp`, binds the tasks in the result to the scope of the expression, and activates them |
| 7 Explicitly aliased parameters | 2027-01-01 | see below |
| `'Range` in a declaration | 2027-01-01 | `T@High`, see `subtype_bounds.md` |

*Step 7.* By 7.6.1 (13/3) the operand for an `aliased` parameter belongs to the object whose initial
value is the call, be it a renaming, the hidden object of an iterator, or a variable.
`Obj_Decl_Action` puts the scope of the object in `Visitor.Aliased_Operands`, and
`Emit_Call_Operands` registers the operand there instead of in the scope of the expression.
A conditional, case or declare expression that is passed by reference is evaluated as a value; its
branches never gave a correct address before.

*Found on the way, and corrected:*

* The default value of a derived type was a copy of the parent's, so it was finalized once too often.
* `(D => 1, C => <>)`, where the default value is not visible, evaluated a whole object for C.
* `T@Checked`, which tests a discriminant constraint, made a copy. A limited object was thus
  finalized twice. Now a new object is moved (`Returned_Operand`), and only the copy of an existing
  one is adjusted, by the caller. The same holds for components of arrays.

What is left:

* At library level the operand for an explicitly aliased parameter is still finalized too early.
* In a membership test whose choices do not determine a type, with an overloaded function as the operand,
  the operand is still evaluated more than once. So is a volatile or atomic variable.
* A conditional expression with branches of a limited type, as a component with a discriminant
  constraint, or as a component of an array.

New tests that pass: C761013 to C761016, and C761018.

*Compiled code* (2026-12-29, at 2546f5b): 210 programs give the same as in the interpreter, 4 differ for
known reasons. The check found one error: a declare expression in a quantified expression that is a condition
gave a wrong result. It was older, but step 5 makes such expressions of `I in F (X)'Range`.
