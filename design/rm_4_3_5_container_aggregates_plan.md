# Container aggregates in strict Ada (RM 4.3.5)

Plan of 2026-12-27, for `[1, 2, 3]`, `["a" => 1]`, `[for X of C => F (X)]` and the
aspect `Aggregate`. Implemented on the same day; section 9 says what was learned. The tests are in
`Tests_RM_4_3_5` of the ACATS_2Y repository: B435001, B435002 and C435002 to C435006,
with objectives 4.3.5-1 to -48 and problems E1 to E4; and `c435001.adb` in ACATS_22.

## 1. What there is to build on

* The grammar accepts all forms, with filters and `<>`, except `use Key =>`. `[...]`
  is a `Container_Aggregate` tree, and is used for arrays.
* The aspect `Aggregate` is parsed and ignored. Aspects whose value is a name
  (`Constant_Indexing` and so on) are kept with the type and found by
  `Aspect_Name`, also for a derived type.
* `Strict_Ada.Expand_Loop` translates loops over arrays, containers, cursors and
  iterators, with filters and `reverse`.
* Delta aggregates are translated to a declare expression with statements in
  its prologue, when a type is tried (`Create_Delta_Agg_Interp`).
* The containers of `lib/ada_rts` have no `Aggregate` aspect, no function `Empty`, no
  `New_Vector`, and an `Append` with the parameter `Count`, but not the one
  without it, which `Add_Unnamed` needs.

The containers of `lib/aaa.a2i` use other operations (`"[]"`, `"<|="`,
`"var_indexing"`), which the engine calls for a `[...]` in ParaSail and Ada202x.

## 2. Alternatives

**Map the aspect to the operators of ParaSail**: `Empty` as `"[]"`, `Add_Unnamed` as
`"<|="`, `Assign_Indexed` as `"var_indexing"`. Little work for `[]` and `[1, 2]`. But
these operators have other profiles; they know nothing of the parameter of
`Empty`, the bounds of `New_Indexed`, or the choice between `Add_Named` and
`Add_Unnamed`; and iterators over Ada containers would still have to be expanded.

**A declare expression**, as for delta aggregates:

    (declare
        C@1 : T := Empty (N);
        Add (C@1, V1);  ...            -- statements
     begin C@1)

The RM defines the aggregate by exactly these calls. The checks of subtypes come
from the calls, and finalization, loops and compiled code from what exists.

The second is recommended.

## 3. Translation

For a type T whose aspect names E(mpty), U(nnamed), K (Add_Named), N(ew_Indexed)
and A(ssign_Indexed):

| Aggregate | Statements |
|---|---|
| `[]` | none; the initial value is `E (0)` or `E` |
| `[V1, V2]`, U given | `U (C, V1); U (C, V2);` with `E (2)` |
| `[V1, V2]`, only A | `A (C, Low, V1); A (C, Low + 1, V2);` with `N (Low, Low + 1)` |
| `K1 \| K2 => V` | one call for each, with a copy of V (AI22-0031-1) |
| `L .. H => V` | `for K@ in L .. H loop K (C, K@, V); end loop;` |
| `for I in R => V` | the loop, with `U (C, V)`, or `K (C, I, V)`, or `A (C, I, V)` |
| `for X of Y when F use Key => V` | the loop with `K (C, Key, V)` in it |
| `K => <>`, indexed | nothing |

* *Which procedures.* The aggregate is indexed as in 4.3.5(25/5). Otherwise K is
  used if there is no U, or if a key is given (AI22-0134-1).
* *The parameter of Empty* is the number of elements if all iterators are ranges.
  Bounds that are not static are put in constants in the prologue, so that they are
  evaluated once. For other iterators it is the default value of the parameter, or
  zero if there is none.
* *Low* is the first value of the subtype of the key parameter of A.
* *Bounds of a named indexed aggregate*: the lowest and highest of the static keys, or
  the bounds of the only association.
* *Class-wide types* (AI22-0111-1): the specific type for the call of `Empty` is that
  of the context if it determines a tag, else the root type; the other calls
  dispatch. This is the least certain part, since the translation is made before the
  tag is known. Possible: `C@1 : T'Class := Tag_Of_Context'Empty`, through a dispatching
  constructor as for a tag-indeterminate call.
* *Limited types*: `C@1` is built from a function call and moved out, as a limited
  delta aggregate.

A program that declares an extension of such a type has to find the operations of
that extension: the names are looked up as `Constant_Indexing` is.

## 4. When the type is not known

`[1, 2]` as an actual parameter may be an array, a container or a set. The
interpretations are tried for each formal type, as for delta aggregates: a type
with the aspect is one more candidate, before the array types. The operands
are copied for each trial, so nested aggregates in overloaded calls cost
2\*\*depth trials in the worst case. Therefore a type should be rejected without
resolving anything, if the form of the aggregate shows that it cannot fit (a key for
a type with U only, positional for K only). To be measured with C435005 E.

## 5. Rules to check

| Rule | Paragraph | Where |
|---|---|---|
| Combinations of the five names | 4.3.5(5) | at the type |
| Profiles, one procedure only, same key and element types | 4.3.5(6 to 11) | at the first use, or the end of the package |
| Not for an array type | 4.3.5(2) | at the type |
| Which procedure each form needs | 4.3.5(24, 26) | expansion |
| Indexed: iterators, filters, contiguous static keys | 4.3.5(28 to 30) | expansion |

As the operations are declared after the type, and nothing in the engine is done
"at the freezing point", errors in the profile would be found at the end of the
visible part. Limitedness is not tracked: that rule stays unchecked.

## 6. The library

* `Aggregate` aspects for `Vectors`, `Doubly_Linked_Lists`, `Hashed_Maps`,
  `Ordered_Maps`, `Hashed_Sets` and `Ordered_Sets`. The indefinite forms are renamings
  of these, so they need nothing.
* `Empty (Capacity)`, `New_Vector`, `Append` without `Count`, with the `Global`
  aspects of the RM. `Empty` for lists has no parameter.
* `[...]` could then replace loops in our own RTS and tests; not planned.

## 7. Steps

1. Read the aspect; keep the five names; check the combinations.
2. `[]` and positional aggregates with `Add_Unnamed`: C435002 A, D to G.
3. Iterated associations: C435002 B and C; `use` in the grammar.
4. `Add_Named`: C435003. Indexed aggregates: C435001, C435004.
5. The library: C435005.
6. Ada 202Y: C435006 A to C, then class-wide types (D), if it can be done with
   reasonable effort.
7. The rules: B435001, B435002.
8. Tests in `testsuite/Ada2Y/container_aggregates`, the suites, the ACATS, compiled code,
   the notes.

Steps 2 and 3 share the treatment of iterators with
`rm_4_3_3_iterated_components_plan.md`; that should be done first or together.

## 8. Risks and questions for the review

* The cost of trying types (section 4).
* Messages must not mention `C@1`, and should name the aspect: "Map has no
  Add_Unnamed, so a positional aggregate is not possible".
* Should AI22-0018-1, AI22-0111-1 and AI22-0134-1 (Ada 202Y) be done now, as
  recommended, since the tests are ACATS_2Y tests, or only what is in Ada 2022?
* Should `Empty` as a constant (Ada 2022, removed by AI22-0002-1) be accepted?
  Recommended: no.

## 9. Progress

All steps are done, except for the tag of a class-wide aggregate (below). The questions
of section 8 were settled as recommended.

* The parser turns the aspect into hidden constants `T@Agg_Empty`, `T@Agg_Add_Named` and
  so on. `Strict_Ada.Expand_Container_Aggregate` makes the declare expression,
  `Find_Aggregate_Op` finds the operations, also those of an ancestor, and
  `Check_Aggregate_Aspect` checks the profiles where the aspect is given.
* *Trials.* An aggregate is tried for several types, and each trial used to note names
  that are not visible, which hid later errors. `Begin_Trial` and `End_Trial` (and the
  captured messages) now nest, so that a trial that fails leaves nothing behind.
* *Copies.* The parts are copied with `Instances.Deep_Copy`. `Unresolved_Copy` lost the
  parameter of an iterated association.
* *Keys that are strings.* `"abc" =>` looked like the name of an operator, and was made
  lower case. This is now done only in the parameter list of a call.
* A prefix that is an aggregate, as in `for X of Vector'([1, 2])`, is evaluated once and
  kept in a constant; otherwise the loop used an object that had been freed.
* Four nested levels of `Vectors` take 6 seconds with the debugging build, so the cost
  feared in section 4 is bearable, though not small.
* `Natural` and `Positive` are different types of the engine. Rules that compare types
  must use `Have_Same_Type`; C435001 found this.
* Overload resolution for the names ignores the modes (AI22-0146-1): two procedures
  that differ only in this way are an error.
* `Append` for a whole vector is still in our `Vectors`, besides the new
  `Append_Vector`, since older programs use it. Therefore this case is
  ignored for our own library, though by 4.3.5(7) `Append` would be ambiguous.

* The full ACATS 4.2 shows no regression: 1625 executable tests and 439 B tests pass. Of
  the 150 tests of ACATS_2Y, 43 pass; most of the others need features of Ada 202Y.

* *Compiled code*: the programs in `container_aggregates` give the same results as with the
  interpreter. Of all programs, 99 are the same and 19 differ, for reasons known
  before (16 need finalization). This was at 7f64039, before the first commits on
  finalization were merged. Since finalization is complete (2026-12-28), only the known
  differences are left; see section 6 of `ada_2022_gaps.md`.
* GNAT 15 rejects or crashes on a `case` expression in a branch of an `if` expression
  (`container_aggregates/conditional.adb`), so the results there were checked by hand.

*Known to be missing:*

* An aggregate of a class-wide type always has the type for which the aspect was
  specified, since a function cannot get its tag from the context here. So the
  assignment in C435006 D fails.
* The rule about limited element types, 4.3.5(11), since limitedness is not tracked
  (B435001, line 212), and that about abstract operations, 4.3.5(11.2).
