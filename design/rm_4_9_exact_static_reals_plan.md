# Exact static real expressions in strict Ada (RM 4.9 (33 to 38), 3.3.2)

Date: 2027-01-01. Tests: C490050 in `ACATS_2Y/Tests_RM_4_9`, topic `exact_reals` in
`testsuite/Ada2Y`.

## The problem

A static expression is evaluated exactly (4.9 (33)), and a named number has the exact value of its
expression. Until now a value of type universal_real was a 64-bit floating point number from the
start, so with `Tenth : constant := 0.1;`, `Tenth + 0.2 = 0.3` was False. A comparison with GNAT
16.2 showed these consequences:

| Example | Was | Should be |
|---|---|---|
| `0.1 + 0.2 = 0.3`, `0.1 ** 3 = 0.001`, `2.0 ** 100 + 1.0 > 2.0 ** 100` | False | True |
| `A : constant := 1.0E400;` `A / 1.0E399` | not a number | 10.0 |
| `X : constant Long_Float := 0.1 + 0.2;` | 0.30000000000000004 | the number nearest to 0.3 |
| `for F'Small use 0.1 + 0.2;` | not 0.3 | 0.3 |
| `Integer (0.49999999999999999999)` | 1 | 0 |
| `1.0 / 0.0` | accepted | illegal |
| `X : Float := 1.0E400;` | accepted | illegal |

## What there is

`PSC.Rationals` has exact fractions, literals in the syntax of Ada, and conversion to the nearest
floating point number. `Strict_Ada.Get_Number` evaluates an expression made of literals, named
numbers, parentheses and operators exactly. It was used for user-defined literals and for the
delta and small of fixed point types only.

## Design

`Strict_Ada.Folded` takes an expression before it is resolved. If `Get_Number` knows its value and
it is real, the result is an equivalent literal, with enough digits that it stands for the nearest
floating point number. The second pass visits this literal, and gives its meaning to the original
node (`T.Sem_Info := Sem_Info (Equiv)`), as it does for static attributes. The original tree is not
changed, so that a larger static expression, or one that uses a named number, still starts from the
exact values. Nothing changes in the interpreter and the compiler.

1. **Arithmetic.** Unary and binary operators, and names of real named numbers.
2. **Relations and membership tests** whose operands are all known, and of which one is real, become
   `True` or `False`. `Get_Position` uses the same, so that they are static where that matters.
3. **Conversion to an integer type** rounds the exact value, away from zero if it is in the middle.
4. **Errors.** Division by zero, and a value outside the range of the largest floating point type.
   Only the declaration of a named number accepts the latter.
5. **Literals** are converted by means of `PSC.Rationals`, which always gives the nearest number.

A user can declare an operator, such as `"+" (L, R : Long_Float)`. If one with operands of a real
type is visible, then `0.1 + 0.2` can be a call of it, so that it is not replaced, except in a
number declaration, where all operators are predefined.

## What is left out

* Constants of a real type, as in `C : constant Long_Float := 0.1;`. `C + 0.2` is static too, but the
  value of C is a machine number anyway (4.9 (38)); only the sum would be exact.
* Static functions and attributes of a real type, such as `Long_Float'Last * 2.0`.
* If the user declares an operator for a real type, then an expression with this operator whose operands
  are literals is not replaced outside a number declaration, even if the expected type is another one.
  It is then evaluated in floating point, as before.
* `X / 0.0` is not reported if X is a constant of a real type.
* Two values of a fixed point type can differ from those of GNAT, since the multiple of the small for a
  literal in between is a choice of the implementation (4.9 (38)).

## Results (2027-01-01)

Implemented as described. The names of named numbers need no attention, as the object already has the
nearest value, except for those that are too large for a floating point number. C490050 passes.

Found by the full ACATS run, and corrected on 2027-01-01:

* `-0.0` is left to the run time. It is the usual way to write a negative zero (CXG2006, CXG2016), and GNAT keeps the sign, too.
* An operator declared by the user in an exponent, `2.0 ** (3 + 1)`, prevents folding, even in a comparison and even if it renames
  another operator of Standard (C87B35C). `Calls_User` finds such operators.
