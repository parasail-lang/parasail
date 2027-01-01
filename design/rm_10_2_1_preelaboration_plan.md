# Preelaborated and pure units (RM 10.2.1)

Status: done 2027-01-01. The objectives and tests are in `ACATS_2Y/Tests_RM_10_2_1`: CA21050, BA21050, BA21051. In Ada2Y:
`preelaboration`, `preelaboration_errors`. The rules are for strict Ada only.

## Which units

`ada_strict.y` marks each aspect or pragma `Pure` and `Preelaborate` and claims the marks when it knows the name of the unit;
`Preelaboration.Note_Unit` records the position of that name, the class and the definition of the aspect. A pragma after a unit
(`pragma Pure (P);`) is part of the next context clause for the parser, and is claimed for the last unit. Errors: a unit that is
not a library unit, a pragma after the first declaration, and one between units that does not name the unit before it.

Nothing happens in a program without such units, and the library itself is not checked. The units of `lib/ada_rts` have
the categories of the RM.

## What is checked

`PSC.Trees.Semantics.Preelaboration`:

* `Check_Unit`: dependences and the parent, except for a `limited with`; the value of the aspect is static.
* `Check_Object`: initial values (`Problem` tells what is wrong with an expression), constraints, and objects that are
  initialized by default. It is called twice, since only after resolution it is known which operators are called.
* `Check_Package`: statements of the package body; access-to-variable types in a pure unit.
* In an instance there is one message, at the instantiation. In a generic body, the formal parameters are as bad as
  can be, 10.2.1 (10 to 10.4).
* `Has_Preelaborable_Initialization`, for the attribute, for the aspect of a type or formal type, and for objects.

The aspect of a type T is the value of a hidden function `T@Preelab`, so that it can refer to formal types. Private types of the
library have preelaborable initialization, except for those in a list in `Has_Preelab` that do not have it in the RM.

## Not done

* The rules of AI22-0051-2 for the functions called in `Type_Invariant` and `Default_Initial_Condition` of a type with the aspect
  (11.11 to 11.16, 11.19, 11.21). Those for `Dynamic_Predicate` and `Type_Invariant'Class` are done.
* User-defined operators in the default of a component are not noticed.
* `function "*" (L, R : Integer) return Integer renames Standard."+";` is taken for a renaming of another `"+"`, if that one
  hides the predefined one. A call of it in a preelaborated unit is then an error, though it should not be.
* In a pure unit, these rules are not checked: external streaming (17/5), allocators (15.3), and the Storage_Size of an
  access-to-constant type (15.5).
* The order of elaboration does not take the categories into account.

## Differences from the ACATS

* BA210033: the error is reported at the `with` clause, not at the pragma after it. BA210044: at the name of the child unit,
  not at the pragma. So BA21003 and BA21004 do not pass.
* BA21A01, line 334, is accepted. It looks legal; see `acats_gaps.md`.

## Fixed on the way

* A pragma at the end of a file was lost if the word `separate` occurs in the file, even in a comment.
* `B : Boolean := not True;` was "not resolved".
