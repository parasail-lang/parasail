# The small of ordinary fixed point types (RM 3.5.9, 3.5.10)

Status: done 2027-01-01. The objectives and tests are in `ACATS_2Y/Tests_RM_3_5_10`: C35A002, C35A003 and B35A002. In Ada2Y: `fixed_point_small` and `fixed_point_small_errors`.

## 1. What was wrong

The engine used the delta as the small. So a `Small` that differs from the delta was ignored, with a warning, and the default was wrong too: it must be a power of two (3.5.9 (8)). With
`type T is delta 0.5 range 0.0 .. 10.0 with Small => 0.1`, the value 1.3 was 1.5.

## 2. Design

* `A2X.Core.Fixeds` has a third parameter, `Small`. Values are multiples of it. Its default of zero stands for the delta, for units in the dialect, and for `Duration`.
* The strict parser makes `Fixeds (Delta, 0, Small).Fixed` of an ordinary fixed point type (`Ordinary_Type`). If the small is not specified, then it is `"binary_small" (Delta)`, a
  function of `A2X.Core.Univ_Real`. A decimal type still has two parameters, as its small is its delta.
* `Note_Type` in the parser records each type and subtype. The aspect, or the clause `for T'Small use X;`, replaces the third parameter (`Set_Small`). The clause comes after the type,
  so names of constants that are declared between the two are replaced by their values (`With_Numbers`).
* The parser reports a `Small` for something else than an ordinary fixed point type, and a second one. `Strict_Ada.Check_Fixed_Point` checks the values: static, real, greater than
  zero, and not above the delta; the delta of a decimal type must be a power of ten.
* A delta of another type than universal real gets a call of `"to_univ"` for `"binary_small"` (`Type_By_Itself` in `static.adb`).

## 3. Found on the way

* `X / 0.1` and `2.0 * X` have type *universal_fixed*, so the result can be assigned to another fixed point type. An operand of type universal real now counts as a fixed point operand (4.5.5 (19.1)).
* A named number that is declared in a subprogram by something else than a literal, such as `N : constant := T'Small`, could not be a parameter of a type: the type descriptor is made before
  the program runs. `Strict_Ada.Expand_Local_Numbers` replaces it by its value.
* `Long_Integer (I)'Image` was not resolved, as the resolved type has the symbol of the type in the library.

## 4. Differences from GNAT

* A value that is not a multiple of the small is rounded to the nearest one. GNAT truncates literals and some results: 0.3 with a small of 1/16 is 0.25 with GNAT, and 0.3125 here. Both are allowed
  (4.9 (38), G.2.3).
* `T'Size` of objects is always 64.

## 5. Left

* The small of a derived type (`type G is new F; for G'Small use ...`): a warning says that it has no effect.
* A clause after the type is frozen is accepted (13.1 (9)).
