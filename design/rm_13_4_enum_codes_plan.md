# Enum_Rep, Enum_Val and Nonblocking (RM 13.4, 9.5)

Status: done 2027-01-01. The objectives and tests are in `ACATS_2Y/Tests_RM_13_4` (CD40050, BD40050), and C950050 in `Tests_RM_9_5`. In Ada2Y: `enum_codes`, `enum_code_errors` and `nonblocking_attribute`.

## 1. What was wrong

* `T'Enum_Rep` and `T'Enum_Val` did not exist, and an enumeration representation clause was parsed and then ignored, without any check.
* `P'Nonblocking` did not exist, except that the aspect of a generic unit could be given.

## 2. Design

* The parser declares a function `T@Enum_Codes` for `for T use (...)`, with the aggregate as the value of an aspect `enum_codes`, in the same way as `T@Blocking`. `Strict_Ada.Find` finds it for subtypes and derived types, and in instances.
* `psc-trees-semantics-enum_codes.ad?` checks the clause, and evaluates the codes when they are needed. An object holds the position number, as before.
  * `T'Enum_Rep (X)` is `Integer'Pos (case Integer'Val (T'Pos (X)) is when 0 => 1, ...)`.
  * `T'Enum_Val (N)` is `T'Val (case Integer'Val (N) is when 1 => 0, ... when others => -1)`. `T'Val (-1)` raises `Constraint_Error`.
  * Without a clause they are `T'Pos` and `T'Val`.
  * `Get_Position` in `strict_ada.adb` evaluates static calls.
* `Globals.Get_Nonblocking` returns the value of `P'Nonblocking`. Within a generic unit it is True for a formal parameter without the aspect; the value in an instance is that of the actual parameter.
* The names in the aspect `Nonblocking` of a generic package are now looked up within the package, so they can be formal parameters.

## 3. Found on the way

* `P.L`, where L is a literal of a type that is derived in the package P, was not resolved without a use clause. `Strict_Ada.Inherited_Literal` changes it to `P.D'Val (...)`. If two derived types in P have the literal, it is still not resolved.
* `T'Digits'Image` and `T'Delta'Image` were lexical errors.

## 4. Left

* `Unchecked_Conversion` and streams use the position number, not the code.
* `X'Enum_Rep`, where X is an object, is an extension of GNAT and not supported.
* `'Preelaborable_Initialization` is part of `rm_10_2_1_preelaboration_plan.md`.
