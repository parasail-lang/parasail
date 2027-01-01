# Elementary parameters by copy (RM 6.2 (3), 6.4.1)

Status: plan, 2026-12-31. Not implemented. The user proposed a temporary at the call site; section 3 compares that with a copy in the called subprogram.

## 1. What is wrong

An `in out` or `out` parameter of an elementary type is passed as the address of the variable, and the body works on the variable itself.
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

## 3. Where to copy

**(a) At the call site**, as the user proposed: a temporary, initialized from the actual for `in out` (and for `out` if the type is an access type or has a default
value), else null; its address is passed, and its value is assigned to the actual after the call.

* Most of it exists (section 2).
* To do: evaluate every kind of name once, by taking its address first; calls of functions within expressions, where a block with statements is not
  possible; calls of entries and of protected operations; the hidden calls that the front end makes.
* The code of each call grows, which matters for the limit of 32,000 instructions for a subprogram.

**(b) In the called subprogram:** it gets the address as now. When it starts, it copies the value to a local variable, which the body uses in place of the parameter. Directly
before a return, it stores the local variable at the address. If an exception ends the call, then nothing is stored.

* One place, for all calls: statements, functions, dispatching, through access values, of formal subprograms, and from compiled code.
* The address is computed once, by the caller, before the call. So the right component is changed even if the body changes `I` or `Q`.
* The postcondition is evaluated before the value is stored, as 6.1.1 (35) says, and sees the local variable.
* `With_Copy_Back` stays as it is for the actuals that need a check or a conversion.
* Only `Return_Op` is emitted at the end of a subprogram, in two places of `dynamic.adb`.

*Recommended:* (b). The effect for the program is that of (a).

## 4. Steps for (b)

1. Objectives and tests in `ACATS_2Y/Tests_RM_6_2`, for the cases of section 1, also with entries, protected operations, generic units, renamings, nested subprograms that
   use the parameter, recursion, and a parameter passed on as an `in out` parameter.
2. `dynamic.adb`: for a by-reference parameter of an elementary type of a subprogram in strict Ada, a local variable with the value, and the location of the parameter is that variable. An
   `out` parameter is copied in as well; that is required for access types and types with a default value, and does no harm for the others.
3. Store the values before each return, after the postcondition.
4. Accept statements and entry bodies, which are not compiled as ordinary subprograms.
5. Measure the time of the sharing benchmarks and of the library. If needed, do not copy in units of the library.
6. Ada2Y, a sample of the ACATS, compiled code; then the full checks, and the notes.

## 5. Risks

* A formal private type of a shared generic unit, or a private type whose full type is elementary, must be recognized where the code is made.
* Parameters of imported operations, and of the units written in the dialect, must stay as they are.
* Code of the library that relies on the variable being changed during the call.
