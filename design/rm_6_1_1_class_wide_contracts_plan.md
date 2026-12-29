# Pre'Class and Post'Class (RM 6.1.1)

Part of the work on `Type_Invariant` (see `rm_7_3_2_type_invariants_plan.md`),
decided on 2026-12-28. Until then the two aspects were taken like `Pre` and
`Post`: they applied to one operation only, and not to those that override it.

The objectives are those of the ACATS tests C611A01 to C611A04, and of B611003,
B611004, B611006, B611007, B611016 to B611019.

## Rules

- An expression also applies to the corresponding operations of all
  descendants, with corresponding parameters (18, 18.1). Within it, the
  parameters have a notional type, so that only primitive operations can be
  called with them (7).
- A class-wide precondition fails if *all* expressions that apply are False
  (33). Postconditions must all be True (35). The specific `Pre` and `Post`
  must be True in addition.
- The postconditions are those of the body that is invoked (37). The class-wide
  precondition is that of the operation *denoted* by the call, although it uses
  the functions that belong to the tag (38).

## How it is done

### The body checks what applies to its own type

The parser keeps the two aspects apart from `Pre` and `Post`, in
`Operation.Tree.Aspects`, as `Pre@Class` and `Post@Class`. In the second pass
`Strict_Ada.Class_Contract` finds those of an operation and of all operations it
overrides (`Visit_Overridden`), and combines them with "or else" or "and then".

An inherited expression is copied (`Strict_Ada.For_Descendant`):

- The name of a parameter becomes that of the parameter in the same place.
- The name of a primitive operation is kept. It is found by the types of the
  operands, so it is the operation of the descendant.
- Any other name is looked up where the aspect was given, and replaced by a
  direct reference to what it denotes there.

This is what the user asked for with class-wide invariants: a copy of the
expression for each descendant. A generic function, as is used there, would not
do for `X'Old`.

### Dispatching calls

If the body of a type D is reached by a dispatching call of the operation of an
ancestor A, then the precondition of A has to be checked, with the functions of
D. If it is True, then so is that of D, which is "that of A or else that of D".
So it does no harm that the body of D checks its own precondition as well. If it
is False, then the call must fail, even if the precondition of D is True.

Therefore the parser declares, next to an operation S with `Pre'Class`, an
operation `S@Checked` with the same parameters, but of type A'Class. It has the
class-wide precondition of S, in which all calls dispatch, and it calls S. A
dispatching call of S is changed to a call of `S@Checked`.

### Names in contracts

The names in a contract are resolved at the end of the enclosing declarations,
so they can denote something that is declared later (`Strict_Ada.In_Contract`).

## Steps

1. Checks in the bodies.
2. Dispatching calls.
3. Legality rules.

## Progress and notes

- Step 1: test `testsuite/Ada2Y/class_wide_contracts`. C611A01 and C611A02
  pass.
- C611A01 to C611A04 needed calls `X.Op (...)` where the first parameter of `Op`
  is of type A'Class and A is declared in another library package
  (`Strict_Ada.Class_Wide_Operation`).
- Step 2: C611A03, C611A04 and C611B01 to C611B03 pass.
  - `S@Checked` is made at the end of the package (`Add_Checked_Operations` in
    `ada_strict.y`). A tagged type is known by its hidden operation
    `@Class_Image`. `Strict_Ada.Checked_Operation` finds it for a call.
  - The type of `X'Old`, where X is a parameter of a tagged type T, has to be
    T, but the tag is that of the actual parameter. It is expanded to
    `T (T'Class (X)'Old)` (`Strict_Ada.Old_With_Tag`).
  - Dispatching calls of functions with a controlling result returned garbage:
    the interpreter returned a class-wide object, but the call had the specific
    type. This had never worked. The call now has the class-wide type, and
    this interpretation is preferred (`Is_Dispatching_Function` in
    `psc-trees-semantics-static.adb`). Test `tagged/controlling_results.adb`.
- Step 3: B611002 to B611007, B611017 and B611019 pass. Test
  `testsuite/Ada2Y/class_wide_contract_errors`; GNAT reports the same errors.
  - The parser checks where the aspects are allowed (9, and 13.1.1 (16)): it
    marks each class-wide aspect, and `Declare_Package` removes the marks of
    primitive operations of tagged types (`Allow_Class_Contracts`).
  - `Strict_Ada.Check_Class_Contracts` checks the other rules (7, 10 to 17.2)
    when the declarations of a package have been seen. Errors in an instance
    are reported at the instantiation.
  - `Strict_Ada.Find_Class_Contracts` returns the operations whose expression
    applies. If the expression `True` applies implicitly (18), then there is
    nothing to check for `Pre'Class`.
  - `Pre` and `Post` on a body that completes a declaration are errors
    (`Strict_Ada.Is_Completion`).
  - Aspects after `is separate` were put after the text of the subunit; they now
    go before the "is" (`Merge_Region` in `ada_strict_subunits.adb`).
- Not done:
  - B611018: a call `Op (T (X))` where the inherited `Op` is abstract because of
    (15) is not reported. B611016 needed synchronized interfaces, which exist since 2026-12-29. It passes.
  - Operators with `Pre'Class`: a dispatching call checks only the precondition
    of the body. The same is true if the controlling operand is of an anonymous
    access type.
  - An operation that is inherited without being overridden, while a function
    used in its class-wide postcondition is overridden: the function of the
    parent is called. By RM 6.1.1(39) it should be the new one.
