# Quantified expressions in strict Ada (RM 4.5.8)

Plan of 2026-12-29. The tests are in `Tests_RM_4_5_8` of the ACATS_2Y repository: C458004 to C458006,
B458002 and B458003. ACATS 4.2 has C458001 to C458003, C458A01, C458A02 and B458001.

## 1. What there is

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

The engine always gives Boolean. By 4.5.8(5/3) the predicate has the type of the whole expression, so
the predicate tells the type, if its operands are names: a component, the loop parameter, a function that is not
overloaded, or `not`, `and`, `or`, `xor` of these, or another quantified expression. If this is a type
derived from Boolean, then the declare expression of section 2 is used, also for ranges, with `Q@` of
this type and `if Boolean (Switch'(P))`. Otherwise the type is Boolean, and any other predicate is an error
as it is now.

Not covered: an overloaded function in the predicate, for which only the context would tell the type.

## 4. Syntax

* One unparenthesized conditional or quantified expression as the only argument of a pragma or a generic
  instance is accepted, as in a call.
* As one of several arguments or components, or after `=>`, `then`, `else` or `begin`, it is reported, with a
  message that says what is missing. Up to now the grammar permits some of these.

## 5. `Overlaps_Storage` and `Has_Same_Storage` (13.3 (73.1/3 to 73.10/3))

Two objects have the same storage if they have the same address. The engine has no contiguous composite objects, so
an object and a component of it are not recognized as overlapping; this is noted as a gap.

## 6. Steps, with a commit after each

1. Declare expressions for containers, iterators, matrices and function results.
2. Types derived from Boolean.
3. Syntax.
4. `Overlaps_Storage` and `Has_Same_Storage`.
5. Final checks: Ada2Y, the full ACATS, ACATS_2Y, the six suites, compiled code; notes.

Tests for each step go to `testsuite/Ada2Y/quantified_expressions` and `quantified_expression_errors`.
