# Components of variants that do not exist (RM 4.1.3)

Item (C) of `ada_2022_gaps.md`, 2026-12-29. RM 4.1.3(15): if the object or value denoted by the
prefix does not have the component, `Constraint_Error` is raised.

The gap was wider than an assignment. Reading an elementary component, using one as a parameter of any
mode, renaming it and `P.X` for an access value were not checked either. A component of an array type
was found missing only because it is null.

| Tests | Before | Now |
|---|---|---|
| New: C413009, what the name is used for | fails | passes |
| New: C413010, kinds of variants and types | see section 3 | see section 3 |
| ACATS C41304B, C391001, C761012 | fail | pass |

The new tests and their objectives are in `Tests_RM_4_1_3` of ACATS_2Y. GNAT passes both.

## 1. How it works

* The parser records a condition for each component of a variant, `Obj_Decl.Tree.Presence`.
  `Strict_Ada.Presence_Check` makes the call `Boolean."check_range" (Condition, True, True)` from it.
  The discriminants in the condition become those of an object with the name `V@1`. Delta
  aggregates use the same function.
* `Add_Presence_Check` in the static semantics resolves this call for each selected component,
  in a region of its own that declares only `V@1`. The result is in `Selection_Semantic_Info`.
* `Selection_Action` in the dynamic semantics evaluates the prefix, says that `V@1` is in the
  register that holds it, and emits the check. So the prefix is evaluated once, and there is no copy
  of the object, whether the name is a value or a variable.
* If the component comes from an ancestor of a tagged type, `V@1` is the ancestor part.
* `Selection.Tree.Is_Unchecked` is for the one case where a missing component is wanted: `T@Extend`
  copies all components of the ancestor part, and those that do not exist are null.

## 2. Cost

A loop with 200,000 times `O.X := O.X + 1` took 3.9 s with the check and 2.3 s before, with the
debugging interpreter on a loaded computer: about 4 microseconds for each use of a component of a
variant. Other components cost the same as before. The check could be left out if the discriminants of
the object are static and have the right values; that is not done.

## 3. Limits

* C413010 converts to a type by its expanded name, `Pkg.T (X)`, which this branch rejects ("NYI:
  Type_Conversion"). That is fixed on `stt/work`; with a use clause, C413010 passes here as well.
* `O.X'Size` is not checked, because the size is known at compile time. GNAT raises
  `Constraint_Error`.
* There is no warning at compile time if the discriminants are static. GNAT gives one.
* Two illegal uses are still accepted: a renaming of, or a loop over, a component that depends on the
  discriminant of an object that can change it (8.5.1(5), 5.5.2(6)).
