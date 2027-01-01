# Elementary parameters by copy (RM 6.2 (3), 6.4.1)

Status: implemented 2026-12-31. The copy is made at the call site, as the user proposed. Section 6 has the results.

## 1. What is wrong

(This describes the state before the change.) An `in out` or `out` parameter of an elementary type was passed as the address of the variable, and the body worked on the variable itself.
By 6.2 (3) such a parameter is passed by copy: the formal parameter is an object of its own, and it is assigned to the variable only if the call
returns normally (6.4.1 (17)). A program compared with GNAT 16.2.0 shows:

| Case | GNAT | We |
|---|---|---|
| The call ends with an exception | the variable is unchanged | it has the new value |
| A postcondition fails (6.1.1 (35), C611053) | unchanged | it has the new value |
| The body assigns to the parameter, then reads the global variable | the old value | the new value |
| The body assigns to the global variable, then reads the parameter | the value of the parameter | the new value of the variable |
| `A (I)` or `Q.C`, and the body changes `I` or `Q` | the component named at the call | the same; correct |
| A function with an `in out` parameter, `X + V` after `X := X + 1` for the actual `V` | the old `V` | the new `V` |
| `out` parameter of an access type, or of a type with `Default_Value` | the value of the actual on entry | the same; correct |

Composite objects are not concerned: we pass them by reference, which 6.2 allows (and requires for tagged types).

## 2. What exists

`With_Copy_Back` in `static.adb` already puts a procedure call into a block with a temporary `X@Copy`, if the actual is a slice, a conversion with another
representation, or a scalar variable with narrower bounds or a predicate of its own (`Copy_Scalar`). It evaluates indices once (`Fix_Indices`), but it
handles only names and array components, so neither `F (X).C` nor `Q.all.C` with a changing `Q`, and only calls that are statements.

## 3. The copy at the call site

The caller makes a temporary, and initializes it from the actual for `in out`, and for `out` if the type is an access type or has a default value; otherwise
it is null. It passes the address of the temporary, and assigns the temporary to the actual after the call. If an exception ends the call, the assignment is not reached.

This is done where the code for a call is made (`Emit_Call` and `Emit_Call_Operands` in `dynamic.adb`), not by more blocks like those of `With_Copy_Back`:

* The address of the actual is computed once, before the call, and kept. So every kind of name works, also if the body changes `I` in `A (I)`.
* All calls written by the user go through this place: statements, functions within expressions, dispatching calls, and those through access values.
* The postcondition is checked in the called subprogram (or in `T@Call` for an access type), so before the assignment (6.1.1 (35)).
* The called subprograms do not change, nor do imported ones or those of the dialect.

`With_Copy_Back` stays for the actuals that need a range check, a predicate check or a conversion afterwards.

*Alternative, not chosen:* a copy in the called subprogram. It makes less code if there are many calls, but accept statements and entry bodies would need it separately,
and the check against the subtype of the actual still has to be at the call.

## 4. Steps

1. Objectives and tests in `ACATS_2Y/Tests_RM_6_2`, for the cases of section 1, also with entries, protected operations, generic units, renamings, nested subprograms that
   use the parameter, recursion, and a parameter passed on as an `in out` parameter.
2. `dynamic.adb`: the temporary, the saved address, and the assignment after the call, for calls of subprograms.
3. Calls of entries and of protected operations, which the front end turns into other calls.
4. Measure the time of programs with many such calls, and the length of the code (a subprogram is limited to 32,000 instructions). No temporary is
   needed if the actual is itself a temporary, as in the blocks of `With_Copy_Back`.
5. Ada2Y, a sample of the ACATS, compiled code; then the full checks, and the notes.

## 5. Risks

* A private type whose full type is elementary, or a formal type of a shared generic unit, must be recognized where the code is made.
* Code of the library that relies on the variable being changed during the call.
* Hidden calls made by the front end, whose parameters must perhaps stay by reference.

## 6. What was done

* `Is_Copied`, `Pass_Copy` and `Copy_Params_Back` in `dynamic.adb`. `Emit_Call` reserves two words for each such parameter, in front of the parameter area:
  one for the copy and one for the address of the actual parameter. The address is stored only if it is in a register that the call would overwrite.
* An `out` parameter is null at first, but has the value of the actual parameter if the type is an access type or has a default value (6.4.1 (12)).
* Values of access-to-subprogram types are large objects. They are really copied, and moved back with `Assign_Word`.
* Explicitly aliased parameters are passed by reference (6.2).
* Entries and protected operations needed nothing else.
* **Assignment to the whole object.** If the body assigned to the array or record that contains the actual parameter, the old object was released, and the saved address referred to
  free storage. The same error occurred for a renaming of a component. So an assignment to a record or an array now replaces its components; only an array that gets
  another length is a new object (`Assigned_In_Place`, `Is_Strict_Ada` in a type descriptor).
* Time, interpreted, on a busy computer: a loop that only calls a procedure with one such parameter takes 5 to 10 percent longer, and assignments of records and arrays 2 to 8 percent.
* Tests: C620050 and C641050 in `ACATS_2Y/Tests_RM_6_2` (both pass with GNAT 16.2.0), and `parameters_by_copy` in Ada2Y. C611053 passes now.
* **Check when a value is copied back (6.4.1 (17)).** `Static.Find_Copy_Back_Check` makes the same check as for an assignment to the actual parameter: range, or predicate. The
  check refers to an object `V@2` in a region of its own, and the dynamic semantics gives it the location of the copy. It is made when code for the call is generated, so for
  all calls, all kinds of names, and for view conversions such as `P (Integer (D))` too. The block that `With_Copy_Back` made for scalars is gone.
* Test C641060; C64103B of ACATS 4.2 passes now. GNAT 16.2.0 fails C641060, since it copies the value back after the enclosing procedure call
  (`GNAT_Issues_RM_6_4_1_Copy_Back.md`).
* Not done: see section 4 of `ada_2022_gaps.md` (slices and some conversions in calls within expressions, and shared bodies of generic units).

## 7. Shared bodies of generic units

Decided 2026-12-31: leave the copy at the call site, and consider this again if more instances are shared (`ada_generic_sharing_plan.md`).

In a shared body it is not known whether a formal type is elementary, so a test is needed when the program runs. The user's point: if the called subprogram made the copy, then
a call could always pass a reference, and only the subprograms declared in the generic unit with a parameter of a formal type would need the test. With the copy at the call site,
every call in the shared body that has such a parameter needs it, also a call of a formal subprogram.

* The caller passes an address in both cases, so the calling convention is the same. The two can be mixed: a second copy only costs time. So a shared body could
  make the copy inside, while other code stays as it is.
* The test must be for a by-copy type. `Is_Small` in the type descriptor is not enough: it can hold for a record with one component, and does not hold for an
  access-to-subprogram type. So the descriptor would need another flag.
* The generic units of `aaa.a2i` are not concerned. `Is_Copied` requires that the operation is declared in strict Ada, so their parameters are passed by reference as before.
