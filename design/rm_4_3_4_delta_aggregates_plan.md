# Delta aggregates in strict Ada (RM 4.3.4)

Plan of 2026-12-27, for `(R with delta C => V)` and `(A with delta I => V)`. The
tests are in `Tests_RM_4_3_4` of the ACATS_2Y repository: B431010, B431011,
B434001, and C434001 to C434003, with objectives 4.3.4-1 to -29 and 4.3.1-D1 to
-D9, and problems D1 to D5. "Progress" at the end says what has been done.

## 1. What there is to build on

* The grammar accepts `(E with delta ...)` and then reports "Not yet supported".
  The form with square brackets is missing.
* An extension aggregate `(E with C => V)` has the same difficulty: it means
  nothing before its type is known. The parser marks it with an item `@Extend`,
  and `Create_Extension_Agg_Interp` translates it when a type is tried.

## 2. Alternatives

**An aggregate that names all components**, with `Base.C` for those that are not
given. It works for a simple record. But a class-wide aggregate must keep
the tag and the components of an extension that nobody can name here, a variant part would
need a `case`, and an array would need a loop with a search for each index.

**Copy, then assign**, which is how the RM describes it:

    (declare
        D@1 : T := E;            -- a variable; T'Class if it is class-wide
        D@1.C := V;              -- a statement
     begin D@1)

The checks of subtypes, lengths, indexes and variants are those of the
assignment statement, and so is the finalization of the old component and the
adjustment of the new one. Bounds, discriminants and tag come with the copy.
The order of evaluation is the one that 4.3.4(18/5) asks for.

The second is chosen. It uses `Declare_Expr` from
`rm_4_5_9_declare_expressions_plan.md`, with statements in the prologue.

## 3. Translation

The parser marks the aggregate with an item `@Delta`, whose value is E. When a type
T is tried:

| Association | Statements |
|---|---|
| `C => V` | `D.C := V;` |
| `C1 \| C2 => V` | one assignment for each, with a copy of V |
| `I => V` | `D (I) := V;` |
| `I \| J => V` | one assignment for each |
| `A .. B => V`, or a subtype | `for K@ in A .. B loop D (K@) := V; end loop;` |
| `for I in Choices => V` | the same, with I as the loop parameter |

* E and V are copied before they are resolved, since several types may be tried.
* T is the *base* type, or the constraint of the context would be applied to the
  copy, which must have the bounds and discriminants of E.
* The value of the whole is moved out of `D@1`, if possible, and not copied again.
* A limited record: E is a function call (7.5(2.7/5)), and `D@1` is moved.

## 4. Rules to check

| Rule | Paragraph | Where |
|---|---|---|
| No box, `others`, positional association or `null record` | 4.3.1(15, 17.3 to 17.6), 4.3.4(11) | parser |
| Square brackets only for arrays | 4.3.4(4) | semantics |
| One type, a record or an array of one dimension | 4.3.4(5, 6, 12) | semantics |
| Distinct nondiscriminant components, of one type | 4.3.1(9, 16) | semantics |
| Not of different variants | 4.3.1(17.7) | semantics |
| No limited component | 4.3.1(17.4), 4.3.4(13) | semantics |

The type must be known without E (problem D5): `(G with delta H => 1) = G` is illegal
if there are two record types. Here an operand is resolved with each type that is
possible, and E has a type of its own, so this program is accepted, as by GNAT.
That is left so; B434001 has two such cases.

## 5. Steps

1. Records: C434001.
2. Arrays: C434002.
3. Extensions, class-wide, controlled and limited types: C434003.
4. The rules: B431010, B431011, B434001.
5. Our own tests in `testsuite/Ada2Y/delta_aggregates`, whose output is compared
   with GNAT; all five suites; the ACATS; the notes.
6. Compiled code with `a2xc.csh`.

## 6. Risks

* `D@1.C := V` for a component that is a constant for the client, such as one of a
  constant record, is no problem, as the copy is a variable.
* Two copies of a large array, if the value cannot be moved. To be measured.
* The error messages must not mention `D@1`, but speak of the aggregate.

## Progress

2026-12-27: steps 1 to 5 are done. `Strict_Ada.Expand_Delta_Aggregate` makes the
declare expression, and `Static.Create_Delta_Agg_Interp` calls it for each type that
is possible and that the base expression can have.

* C434001 to C434003 and B431011 pass. B434001 misses 4 of its 15 errors: the two
  cases of D5, the components of a private type (visible everywhere in this
  implementation) and a limited component. B431010 misses the limited one.
* *Variants.* The engine has no check that a component exists, so
  the expansion declares a constant `Check@N` whose value raises `Constraint_Error`
  if the condition for the presence of the component is not True for `D@1`. The
  names in that condition are looked up where the type is declared.
* *Several choices in an iterated component*, `for I in 1 | 3 => ...`, are accepted
  by the grammar for all array aggregates now, but reported as "Not yet supported"
  outside a delta aggregate (see `rm_4_3_3_iterated_components_plan.md`).
* `X'Old` can be used in any part of a delta aggregate. So the statements in the
  prologue of a declare expression are searched for entry temporaries too.
* The base is finalized at the end of the statement. GNAT keeps some of these
  objects until the end of the block, which `delta_aggregates/tagged_types.adb`
  shows in its counts of live objects; the rest of the output is the same.
* Found in declare expressions and corrected: the object in
  `T'(declare ... begin Q).C` was finalized before the component was read, and a
  constant declared in a class-wide actual parameter kept the tag of its value.
* Our own tests: `testsuite/Ada2Y/delta_aggregates` and `delta_aggregate_errors`.
* Compiled code (`a2xc.csh`), 2026-12-27: C434001 and C434002 pass. C434003 fails for the
  controlled components, as finalization is not supported in compiled code yet.
