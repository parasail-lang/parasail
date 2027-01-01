# Renaming of slices and of named numbers (RM 8.5.1)

Status: done 2027-01-01. The objectives and tests are in `ACATS_2Y/Tests_RM_8_5_1`: C851050, B851050. In Ada2Y:
`slice_renaming`, `slice_renaming_errors`.

## The problem

An array is a record with its bounds and components. A slice is a new one, so there is nothing that a name for a
slice of a variable could refer to. `K renames N;`, where N is a named number, was analyzed as a renaming of an object.

## Named numbers

`Obj_Decl_Action` turns `K renames N;` into `K : constant := N;`. With a subtype mark it is an error, since the type of N is
universal. `Obj_Decl.Is_Renamed_Value` tells a constant that comes from `K renames F;`, where F is a function, from a number.

## Slices

`S : T renames V (L .. H);` is declared as follows, by `PSC.Trees.Semantics.Slice_Views`:

    S@Whole renames V;
    S@Range : constant := "slice_range" (S@Whole, L .. H);   --  checks the bounds
    S@First : constant := "slice_first" (S@Whole, S@Range);
    S@Last  : constant := "slice_last" (S@Whole, S@Range);
    S : T renames S@Whole (S@First .. S@Last);

V, L and H are evaluated once. If V is a variable, then

* `S` becomes `S@Whole (S@First .. S@Last)` where it is used, and an assignment to it a call of `Set_Slice`;
* `S (I)` becomes `S@Whole ("slice_index" (S@Whole, S@Range, I))`, which checks I, without a copy of the slice;
* `S (A .. B)` becomes a slice of `S@Whole`, with a check in `"slice_end"`.

A renaming of S is an alias of S. If V is a constant or a value, then S is a constant with a copy, as before. An actual slice
for a generic formal object of mode `in out` is declared in the same way in the instance.

The new operations are in `A2X.Core.Array_Types` (`lib/aaa.a2i`), so compiled code needs `-b3`.

## Fixed on the way

* `V (T)`, where T is a scalar subtype, is a slice. It was "ambiguous" for a String; now it can be read and assigned.
* `V (2 .. 4) (5) := X;` raises `Constraint_Error`.
* A component of a slice, and a slice of a slice, can be an actual for an `in out` parameter.
* An assignment to a slice of a constant is reported even if there are other errors.

## Limitations

* `S renames V (T);` is still "not yet supported": the parser does not know that T is a subtype.
* In `S (F .. G) := X;` the lower bound F is evaluated twice. This matters only if it calls a function with side effects.
* For a slice of a slice as the target, `V (1 .. 5) (2 .. 7) := X;`, only the bounds of V are checked.
* The rule 8.5.1 (5/5), on slices that depend on discriminants, is not checked.
* Messages can show the hidden names, such as `S@Whole`.
