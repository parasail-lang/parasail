# Static expression functions (RM 6.8, 4.9)

Status: done 2027-01-01. The objectives and tests are in `ACATS_2Y/Tests_RM_6_8`: C680050 and B680050. In Ada2Y: `static_functions` and `static_function_errors`.

## 1. What was wrong

* The aspect `Static` was ignored. A call of an expression function could be used in a named number or a choice, as any expression can, but not in the definition of a type, where the front end needs the value before names are resolved.
* None of the rules of 6.8 (3.6, 5.1-5.8) were checked.
* A named number could have a value that is not static, such as a variable (3.3.2 (3)).
* Conditional expressions, membership tests, `'Max` and `'Min`, `not` of a modular value, and comparisons of enumeration values could not be used in the bounds of types.

## 2. Design

* `psc-trees-semantics-static_functions.ad?` has the rules: `Check_Declaration`, `Check_Completion` and `Check_Number`. `Find` returns the static function for a call.
* The value of a static call in the definition of a type is found in `strict_ada.adb`:
  * `Expand_Static` replaces a call with the expression of the function, with the actual parameters in place of the formal ones. `Open_Functions` prevents endless recursion.
  * `Get_Position` evaluates discrete expressions, and returns as soon as the value is known, so that parts that are statically unevaluated cannot fail (4.9 (32.1/3)).
  * `Expand_Local_Numbers` folds discrete parameters to literals, and leaves real expressions for the evaluation of numbers that existed before.
* Calls in other places are ordinary calls: choices and named numbers are evaluated anyway.
* `Get_Truth` gives the value of a static Boolean expression. `Static_Boolean` of `loop_rules.adb`, used for the values of aspects, calls it.

## 3. Left

* A call in the definition of a type is replaced before names are resolved, so an actual parameter of the wrong type is accepted there.
* `Integer (4.0)`, a conversion of a real value, is not accepted in the bound of a type.
* A `case` whose selector is a qualified expression or `V + 1` is not checked for missing and duplicate choices.
* `N : constant := Integer'Value ("3")`, `R'Size` of a composite type and a formal object of a generic unit are accepted in named numbers, although they are not static.
* Type invariants (5.8) and inherited functions (3.7) are not checked.
