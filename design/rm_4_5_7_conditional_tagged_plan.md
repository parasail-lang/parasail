# Conditional expressions of tagged types (RM 4.5.7, 3.9.2)

Status: done 2027-01-01. The objectives and tests are in `ACATS_2Y/Tests_RM_4_5_7`: C457050 and B457050. In Ada2Y: `conditional_class_wide` and `class_wide_errors`.

## 1. What was wrong

* `(if B then X else Y)`, where X and Y are of different types D and E, was ambiguous or not resolved, also where `T'Class` is expected.
* A class-wide expression was accepted where a specific type is expected, as in `V : T := C;`. That copied only the part that belongs to T.
* `T (F)`, where F is a function without parameters whose result is class-wide, was not resolved.

## 2. Design

* When the branches have been visited, `Class_Of_Branches` in `static.adb` looks at their types. If they are different tagged types, then the expression can only be of a class-wide type
  (4.5.7 (8)), so each branch is converted to `A'Class`, where A is the nearest common ancestor. Raise expressions stay as they are, and nested conditional expressions are treated branch by
  branch, as they would be one list with `elsif`.
* `Resolve_Expression` reports a class-wide expression where a specific tagged type is expected (3.9.2 (9)). This includes conditional expressions of which only some branches are
  class-wide (4.5.7 (17)).

* Found with ACATS C457004 and C540002: the selector of a case statement or expression can be an overloaded call, of which only one result is discrete (5.4 (4)). `Prefer_Type` chooses it.

## 3. Left

These are accepted, although they are illegal:

* a class-wide component value in an aggregate, `(C => X)`, and a class-wide actual for a specific type in a call that does not dispatch;
* `X = Y` where only one operand is class-wide;
* `T'Class'(X)`, where X is of a specific type (4.7 (3)).

If the types have no common ancestor but implement the same interface, then the branches have to be converted in the source, as in `I'Class (X)`.
