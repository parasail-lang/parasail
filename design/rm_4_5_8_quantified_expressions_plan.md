# Quantified expressions in strict Ada (RM 4.5.8)

Plan of 2026-12-29, implemented the same day; section 7 has the results. The tests are in `Tests_RM_4_5_8` of the ACATS_2Y repository: C458004 to C458006,
B458002 and B458003. ACATS 4.2 has C458001 to C458003, C458A01, C458A02 and B458001.

## 1. What there was

| Works | Fails |
|---|---|
| Ranges, enumerations, `reverse`, filters | Containers, `for all E of V`: "does not support forward iteration" |
| Arrays with one dimension, slices | Iterators, `for some C in V.Iterate`: "Iterate is not visible" |
| Nested, in contracts, predicates, expression functions | Arrays with several dimensions |
| Stopping early, exceptions, no values (C458001 to C458003) | A function result as the array: an internal error in `dynamic.adb` |
| The predicate is a master for each value (7.6.1) | A type derived from Boolean |
| | `pragma Assert (for all ...)` and `new G (for all ...)` without a second pair of parentheses (B458001) |

Two errors are not reported: a quantified or conditional expression without parentheses as a part of
another one, `(if B then for some ...)` and `(for all I in R => for some ...)`.

C458A01 and C458A02 also need `X'Overlaps_Storage` (13.3), which the foundation F458A00 uses, and so does F552A00.

## 2. Alternatives for containers

| | Alternative | For | Against |
|---|---|---|---|
| A | Teach the quantified expression of the engine about cursors | One instruction | Changes `dynamic.adb` and the compiler; matrices and function results remain |
| B | Make a declare expression with a loop, as for reductions | Only the front end; every kind of loop works at once, with its filter, `reverse`, tampering checks and finalization | None found |

Recommended: B, and only for what the engine does not do already, so that ranges and simple arrays stay
as fast as they are:

    (declare
        Q@ : Boolean := True;                --  False for "some"
        for E of V when F loop
           if not P then Q@ := False; exit; end if;
        end loop;
     begin Q@)

`Expand_Loop` is called in the first pass before the expression has any scope of its own, so the tree can
be replaced there. The loop is then expanded like any other one. Leaving it with `exit` finalizes the iterator, which
ends the prohibition of tampering.

## 3. Types derived from Boolean

By 4.5.8(5/3) the predicate has the type of the whole expression, so the predicate tells the type when it
has been resolved. If this type is derived from Boolean, then it becomes the type of the quantified
expression; for the declare expression of section 2, the value is `Switch (Q@1)`. The short-circuit
forms are treated in the same way, since they are often predicates.

Not covered: a predicate that could be of several boolean types, such as a call of an overloaded
function, for which only the context would tell the type; Boolean is preferred. An old gap remains: an operand
of a type derived from Boolean is accepted where Boolean is expected, as in `B := S;`, because a condition
can be of any boolean type.

## 4. Syntax

* One unparenthesized conditional or quantified expression as the only argument of a pragma or a generic
  instance is accepted, as in a call.
* As one of several arguments or components, or after `=>`, `then`, `else` or `begin`, it is reported, with a
  message that says what is missing. Up to now the grammar permits some of these.

## 5. `Overlaps_Storage` and `Has_Same_Storage` (13.3 (73.1/3 to 73.10/3))

Two scalar objects have the same storage if they have the same address. Composite objects are compared by
the pointer to their value, which is also passed for a parameter. The engine has no contiguous composite objects, so
an object and a component of it are not recognized as overlapping. A parameter of a class-wide type is a
new object, and overlaps with nothing. Both are gaps.

## 6. Steps, with a commit after each

1. Declare expressions for containers, iterators, matrices and function results.
2. Types derived from Boolean.
3. Syntax.
4. `Overlaps_Storage` and `Has_Same_Storage`.
5. Final checks: Ada2Y, the full ACATS, ACATS_2Y, the six suites, compiled code; notes.

Tests for each step go to `testsuite/Ada2Y/quantified_expressions` and `quantified_expression_errors`.

## 7. What was done, and learned

| Step | Commit | Tests that pass now |
|---|---|---|
| 1 Declare expressions | a7e674d | C458004, C458005 |
| 2 Derived Boolean types | 19905b1 | C458006 |
| 3 Syntax | 586ce2a | B458001, B458002, B458003 |
| 4 Storage attributes | 314fd29 | C458A02 |

* `Needs_Loop` in `psc-trees-semantics-strict_ada.adb` decides whether the engine can do an expression
  itself; if not, `Expand_Quantified` makes the declare expression. The loops that the front end makes for
  type invariants stay with the engine.
* `X'Old` in the predicate is evaluated before the loop: `Move_Old` declares a constant for it.
* A name declared in an actual parameter, such as a loop parameter, must not be marked as a name of the
  instance (`Inner_Names` in `psc-trees-semantics-instances.adb`).
* A loop over the cursors of `F'Result` in a postcondition raises `Program_Error` if F returns by copy, since the
  cursors belong to another container. This is right.
* C458A01 fails only in the comparison of two cursors of the foundation, not in a quantified
  expression; see `X'Access` under "Known gaps" in `ada_rts_notes.md`. C552A01 and C552A02, with the
  similar foundation F552A00, still fail as well.

**Final checks** (314fd29), compared with b5274f3, the merge before step 1. The full ACATS has 2224 passes
(2219 before). None is lost but CXG2011, which timed out and passes when it is repeated. The six suites have only the
known failures. Compiled code: at b5274f3, 277 programs the same, 96 skipped, 6 different for known reasons; the check of 314fd29 is under way.
