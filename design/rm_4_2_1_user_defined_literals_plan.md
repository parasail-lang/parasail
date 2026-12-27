# User-defined literals in strict Ada (RM 4.2.1)

Plan of 2026-12-27, for the aspects `Integer_Literal`, `Real_Literal` and
`String_Literal`. Its implementation was approved on 2026-12-27, before that of big
numbers. The tests are in `Tests_RM_4_2_1` of the ACATS_2Y repository: B421001 and C421001 to C421003, with
objectives 4.2.1-1 to -25 and problems L1 to L3. `Big_Integer` and `Big_Real` depend
on this feature; see `rm_a_5_big_numbers_plan.md`.

## 1. What there is to build on

* A numeric literal in strict Ada is an identifier with the spelling of the source,
  such as `16#fF#`, so nothing is lost.
* Its type is `Univ_Integer` or `Univ_Real`. When an operand with a universal type
  meets another type, `Create_From_Univ_Call` looks for a conversion. It has a special
  case for strict Ada already, `Create_Strict_Literal`: character literals and string
  literals for array types.
* Aspects with the name of a subprogram are kept with the type and inherited
  (`Aspect_Name`).

## 2. Alternatives

**Define the operator `"from_univ"` of ParaSail** for the type, which gets a `Univ_Integer`.
The engine would do the rest, also for named numbers. But the function of the user
gets a string, and the characters of the literal are lost: `1_000` and `16#FF#` have to
arrive as they were written (4.2.1(8/5)).

**Replace the literal by a call** when the conversion is looked for: `12` becomes
`Make ("12")`, where `Make` is found with the type. This is a further case in
`Create_Strict_Literal`, and the definition in the RM.

The second is recommended.

## 3. Work

1. *Literals.* In `Create_Strict_Literal`: if the operand is a literal and the type
   (or the root of its derivation) has the aspect of that kind, then return the call.
   The string is a literal of type `String` or `Wide_Wide_String`; the name is that of the
   operation of the derived type, if it overrides it.
   C421001 A, B, E, F; C421002 A.
2. *Only literals.* An object of type `Integer`, or `1 + 1`, is not converted. The latter
   is `"+" (Make ("1"), Make ("1"))`, if there is such an operator, so the operator of the
   type must be preferred to that of `Univ_Integer`. C421001 C, D and G; B421001 C.
3. *Conditional expressions* whose parts have several kinds: each part gets the
   expected type of the whole. C421001 C, where GNAT fails.
4. *Named numbers.* The value is known at compile time: `Make ("-60")`. C421003 A.
5. *Named numbers of type universal_real*, with the function that has two parameters.
   See section 4. C421003 B.
6. *Rules*: the profile of the function, not for numeric and string types. B421001.
7. Tests in `testsuite/Ada2Y/user_defined_literals`, the suites, the ACATS, compiled code,
   the notes.

## 4. Named numbers of type universal_real

The RM wants numerator and denominator in lowest terms. Today `Univ_Real` is a
64-bit float, also at compile time, so `1.0 / 3.0` is not exact. This is an error for
ordinary programs too: with

    Tenth : constant := 0.1;

the static expression `Tenth + 0.2 = 0.3` is False with a2xi, and has to be True (4.9(33)).

| Alternative | |
|---|---|
| Convert the float to a fraction | Simple; gives 1/2 for 0.5, but not 1/3 for `1.0 / 3.0`. Wrong |
| A small evaluator for the initial value of a named number, with a numerator and denominator of type `Univ_Integer` | Literals, `+ - * / **`, `abs`, other named numbers. Used for user-defined literals only. About 150 lines |
| The same for all static expressions of type universal_real | Also corrects the error above. More places to change |

The second is chosen as a first step, written so that the third can use it. The
arithmetic is that of the new package `PSC.Rationals`, which big numbers and
`PSL::Core::Rational` use too; see `rm_a_5_big_numbers_plan.md`, section 5.

## 5. Risks and questions for the review

* A literal in an overloaded call is tried for each type, and each trial makes a call
  tree. This matters only for types with the aspects.
* A literal with a class-wide expected type calls the function of the root type.
* Limited types: is `L : Lim := 2.5;` legal (problem L1)? The implementation would accept
  it without further work. Recommended: accept it.
* The function is called each time the literal is evaluated. If it is a pure function
  (`Global => null`), then the value could be kept, as constants of `Big_Integer` in a loop
  deserve. Not planned now.

## 6. Progress

Implemented on 2026-12-27. B421001, C421001, C421002 and C421003 pass.

* The parser declares a hidden constant for each aspect, with the name of the function.
  `Strict_Ada.User_Literal` makes the call, `Check_Literal_Aspect` checks the profile, and
  `Get_Number` evaluates named numbers with `PSC.Rationals`.
* The lexer normalizes numbers (`007`, `16#ff#E1`), but the function must get the original
  text, so `PSC.Literal_Texts` keeps it where it differs.
* If both an operator of a universal type and one of a type with these aspects are possible,
  the first is preferred (8.6(29)).
* A literal of a limited type is accepted (problem L1).
* Corrected on the way: `A : Ptr := (if B then new T else null);` was rejected.
