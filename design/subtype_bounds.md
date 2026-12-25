# Design note: how subtypes know their bounds

This settles the question left open in section 3 of `ada_rts_plan.md`. It
covers strict Ada units only. Nothing here is checked at run time yet.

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

## For the checks to come

A check at a conversion to subtype `S` can use the same constants: compare
with `S@First` and `S@Last` and raise `Constraint_Error`. The bounds of a
generic formal type are not available this way, because the name is looked up
at compile time in the formal's scope (`T'First` of a formal type fails). The
instance would have to supply them.
