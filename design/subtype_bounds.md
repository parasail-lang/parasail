# Design note: how subtypes know their bounds

This settles the question left open in section 3 of `ada_rts_plan.md`. It
covers strict Ada units only.

## Hidden constants

Each type or subtype declaration with a constraint is followed by hidden
constants that hold its bounds. Being ordinary constants, they are evaluated
once, when the subtype is elaborated, as Ada requires. Their names contain
`@`, so no Ada name can clash with them.

| Name | Meaning |
|------|---------|
| `T@First`, `T@Last` | Bounds of a scalar subtype |
| `T@First_N`, `T@Last_N` | Bounds of dimension N of a constrained array subtype |
| `T@Index_1` | Index subtype of an array type |
| `T@High_N` | The last bound, if the range is `X'Range` and X calls a function: `T@First` evaluates X once, and sets this variable (`Strict_Ada.Evaluate_Range_Once`) |
| `T@Comp` | Component subtype |
| `T@Row` | For more than one dimension, the type of a row |
| `T@Bound_N` | Bounds of dimension N, as `T'@Index_N` |
| `T@Init` | Default value of a record type |
| `X@Type` | Subtype of an object, when it has no name |
| `anonymous@subtype_N` | A subtype written in place |

The strict parser (`Declare_Bounds` in `ada_strict.y`) creates them.
`PSC.Trees.Semantics.Strict_Ada.Find` looks them up: first next to the type
itself, then next to the type it is a subtype of or derived from. A subtype
without a constraint of its own therefore gets its parent's bounds. A derived
type converts its bounds to the new type.

`Standard.Positive` and `Standard.Natural` come from the library, which is
written in the dialect, so `Strict_Ada.Standard_Bound` knows their bounds.

## Uses

`S'First`, `S'Last`, `S'Range`, `X in S`, `for I in S`, array index ranges,
aggregates with `others`, and default initial values.

## Alternative not taken

`ada202x_examples/properties.a2x` makes each subtype an object of a
`T'Properties` type. That needs a run-time object per subtype and changes to
the shared semantics. Hidden constants needed only name lookup.

## Bounds of real and predefined types

* The range of a floating- or fixed-point type also declares `T@First` and
  `T@Last`. Without a range, `T'First` comes from `Float'First` and so on in
  the library.
* The bounds of a derived type are wrapped in a conversion, as in
  `Whole (Integer'Last)`.
* `T'Base'First` and `T'Base'Last` are looked up as `@Base_First` and
  `@Base_Last`, and give the bounds of the representation.

## Checks

The front end adds a call of a library operation where Ada requires a check.
The operations have quoted names, so they are found through the type of the
operand, even for a type derived in a nested package.

| Operation | Checks | Added for |
|---|---|---|
| `"check_range" (V, First, Last)` | value in range; returns `V` | conversion, qualified expression, assignment, initial value, parameter, result, component of an aggregate |
| `"slide" (A, First, Last)` | length; returns `A` with new bounds | conversion or initial value of a constrained array |
| `"slide_to" (A, Target)` | length | assignment to an array |
| `"check_bounds" (A, First, Last)` | bounds are equal | qualified expression of a constrained array |
| `"check_length" (A, First, Last)` | length only | array parameters |

The plan asked for a dedicated PSVM instruction. A builtin operation per
scalar type was chosen instead: it needs no change to the instruction set, to
the compiler back end or to the other four languages. If checks turn out to be
expensive, the builtin can become an instruction without changing the front end.

A check is left out when the value is known to be in range at compile time
(`Strict_Ada.Always_In_Range`). This is more than an optimization: a type's
parameters are evaluated before constants that need a library call are
finished, so a check left inside a type's bound can fail wrongly.

The components of an aggregate are checked one by one, in a copy that has not
been visited (`Unresolved_Copy`), because nodes added to a visited tree are
never resolved. The value `T'@Default` of an uninitialized component is null,
and is not checked.

An operand that has been wrapped is remembered in `Already_Checked`
(`psc-trees-semantics-static.adb`), so visiting it again adds no second check.

The bounds of a subtype are checked when it is elaborated: `S@Last` is
initialized by `"check_last" (Last, First, Low, High)`, which raises
`Constraint_Error` unless `First .. Last` is null or within the range of the
parent subtype, or of the index subtype for an index constraint
(`Strict_Ada.Checked_Last`). A subtype of `T'Base` has an `S@Of_Base`, which
turns this off.

If a variable of a scalar subtype with its own bounds is passed as an `out` or
`in out` parameter, the call uses a copy with the subtype of the parameter, and
then assigns it to the variable, with a check (`With_Copy_Back`).

An access subtype with a constraint has `S@Fits` and `S@Checked_Access`; see
"Variants, constraints and derived types" in `ada_rts_notes.md`.

## Not checked yet

* Copying back into a component of an array, or an access parameter.
* The length of each row of a multi-dimensional aggregate; only the number of
  rows is checked.
* The inner slice of `A (1 .. 5) (2 .. 3)` against the outer one.
* The constraint of an access type's designated subtype against its index
  subtype (C35003A), and the bounds of an array subtype named by a subtype mark,
  `V : A (Index_Subtype)` (C36172A).
* Overflow in types narrower than 64 bits.
