# Subtype predicates in strict Ada (RM 3.2.4)

Plan of 2026-12-27, for `Static_Predicate`, `Dynamic_Predicate` and
`Predicate_Failure`. Approved the same day; section 6 says what is done. Big numbers
were implemented without it (decision 5 in `rm_a_5_big_numbers_plan.md`).

Predicates are part of Ada 2012, so the ACATS 4.2 has tests for them, and
new ones are not proposed:

| Tests | Today |
|---|---|
| C324001 | Ends with an unhandled `Assertion_Error` |
| C324002, C324003, C324006 | Fail: a check that should be made is not |
| C324004, C324005 | Rejected at line 253, "use of operation not resolved" |
| C457005 (quantified expressions and predicates) | Fails |
| B324001 to B324004 | 104 of 109 errors are missed |
| Others that mention a predicate, such as B457004, B490004, B540001, C540003, C550001 | To be looked at one by one |
| `Tests_RM_A_5` of ACATS_2Y: `Big_Positive`, `Big_Natural` | Fail in part |

## 1. What there is to build on

* The aspects are parsed and then ignored, without a message.
* `Strict_Ada.Checked (Value, Sym, From)` is called wherever a value is converted to a
  subtype: objects, assignments, components, results, qualified expressions and
  conversions. It adds the check for a range, for discriminants, or for the
  designated subtype of an access type. `Param_Check` does this for parameters.
* For discriminants, the parser declares hidden functions next to the type, and
  `Checked` adds a call of them. Predicates can be done in the same way.

## 2. Approach

For a declaration of a subtype or type S with predicates, the parser declares

    function S@Satisfies (S@Value : S'Base) return Boolean is
      (P1 and then P2);             --  the predicates given for S itself
    function S@Checked (S@Value : S'Base) return S'Base;
                                    --  S@Value, or an exception

where S inside of P1 and P2 means the parameter (the "current instance"). The
predicates of the parent subtype come first (3.2.4(29.2/4)), after the constraint. The
second function raises `Assertion_Error`, or evaluates `Predicate_Failure`, which
can raise its own exception, as in `(raise Program_Error)` for big integers.

A predicate is not part of the type, so `S@Satisfies` is looked up from the symbol of
the subtype, and through the chain of subtype marks from which it is made.

| Alternative | |
|---|---|
| Hidden functions, as above | As for discriminants. The predicate is resolved where it was written, so the names in it have the right meaning. Recommended |
| Copy the expression to each place where it is checked | Names could mean something else there; code grows |
| A pointer to the function in the type descriptor | Subtypes have no descriptor of their own |

## 3. Work

1. *Declarations.* The two functions, also for private types whose full type has the
   predicate, derived types, and generic formal types with an actual that has one.
2. *Checks* in `Checked` and `Param_Check`: after the constraint. Also for arrays and
   records, for which `Checked` often has nothing to do today. An uninitialized
   object is checked only if some part has a default value (31/5).
3. *Parameters* of mode `out` and `in out`, by reference: the subtype of the actual is
   checked after the call (31/5).
4. *Membership tests*, `X in S`, and `S'Valid`, with the predicate, even where checks are
   disabled.
5. *Static predicates*: `for X in S`, `case` with choices, `S'First_Valid`, `S'Last_Valid`. The set of
   values is computed at compile time, as a list of ranges.
6. *Rules*: what a static predicate may contain (15/3 to 22/3); where a subtype with a
   predicate cannot be used: as an index subtype, with `'First`, `'Last` and `'Range`, in
   a loop if it is dynamic (25/3 to 28/3).
7. *Assertion_Policy*: `Ignore` has no effect today. It is needed for C324003 and for
   some of the others, and concerns `Pre`, `Post` and `Assert` as well. A separate step.
8. The library: predicates in `Ada.Text_IO` (`File_Type` with `Predicate_Failure`, see
   C324003 and A.10.1), and in big numbers.
9. Tests in `testsuite/Ada2Y/predicates`, compared with GNAT; the suites; the ACATS;
   compiled code.

Steps 1 to 4 are what programs need, and what big numbers need. Steps 5 and 6 are
independent of them.

## 4. Risks

* *Speed.* Each assignment to a variable of `Valid_Big_Integer` calls a function. A check is
  left out if the value is known to be of the same subtype, as for ranges today.
* *Recursion.* A function whose parameter is of the subtype S, called in the predicate of
  S, checks S again, without end. GNAT gives a warning. The parameter of the hidden
  functions is of the base subtype for this reason.
* *Freezing.* A predicate can name functions that are declared after the type, in the
  same package. The hidden functions have to be placed where the type is
  frozen, or their bodies have to be resolved late, as expression functions are.
* A predicate for which nothing was checked so far may be False in programs that
  run today, among them the library and the examples.

## 5. Questions for the review

Not answered one by one; the proposals below are followed.

1. Is the order right: checks and membership tests first (steps 1 to 4), then static
   predicates and rules (5 and 6), then `Assertion_Policy` (7)?
2. `Type_Invariant` (7.3.2) is not checked either, and would use the same kind of hidden
   functions. Should it get a plan of its own afterwards?
3. Predicate checks are enabled if no policy is given? The RM leaves the default to the
   implementation; `Pre`, `Post` and `Assert` are always checked here, so the same is
   proposed.

## 6. Progress and notes

*Done:* the hidden functions, the checks for objects, assignments, components, results,
conversions, qualified expressions, allocators and parameters, also of arrays, null
procedures and expression functions; default initialization; `out` and `in out`
parameters; membership tests; `'Valid`; loops, choices of `case`, `'First_Valid` and
`'Last_Valid` with static predicates. The programs in `testsuite/Ada2Y/predicates`
print the same as with GNAT, with the exceptions below. C324001 to C324006, C457005,
C540003 and C550001 pass.

What is declared for a subtype S (`Declare_Predicates` in `ada_strict.y`):

| Name | |
|---|---|
| `S@Plain` | S without its predicates; the type of the parameters below |
| `S@Satisfies (V)` | The predicates of S itself; those of its ancestors are added by `Satisfies_Predicates` in `Strict_Ada` |
| `S@Required (V)` | The same, or else an exception with the message or the exception of `Predicate_Failure` |
| `S@Enforced (V)` | V, or an exception |
| `S@Static_Predicate` | Says that all predicates of S are given by `Static_Predicate` |
| `S@Unchecked` | Says that the assertion policy for the predicates of S is `Ignore` |

* *Names declared later.* The check that a name is declared before its use is left out
  in these functions (`Is_In_Predicate`). In a package the bodies are analyzed after all
  the declarations; in the declarations of a subprogram or block, `Operation_Action`
  postpones the bodies to the end of the enclosing operation.
* *Checks without end.* For a derived type, the call of `S@Enforced` is itself converted,
  and the conversion was checked again. The component `Is_Checked` of `Invocation.Tree`
  now says that a conversion has its checks already. It replaces a global variable,
  which did not survive a copy of the tree.
* GNAT goes into endless recursion if a predicate of a private *type* calls a function
  with a parameter of that type. Here the predicate is evaluated without it.

* *Parameters.* The body of an operation with a parameter that has a predicate begins
  with a constant `P@Check` for each such parameter. A null procedure or an expression
  function gets the same, so `Is_Null_Body` has to recognize it.
* *Results in parameters.* After the call, `With_Copy_Back` checks an `out` or `in out`
  actual of a composite type by an `if` statement with `S@Required`. If the actual is a
  component of an array, its indices are first saved in constants `X@Index`, so that they
  are evaluated once.
* *Which `"="`.* The generated comparisons must be marked `Is_Predefined`. In an instance
  of a generic with a formal `"="`, they called that function, which had the same check.
* *Static predicates.* `Get_Subtype_Set` in `Strict_Ada` calculates the set of values of
  a scalar subtype, as a list of ranges. A loop keeps its iterator, which goes from the
  first to the last of these values, and gets a filter. A subtype used as a choice of a
  `case` is replaced by the ranges.
* A `case` without `others` whose selector has a predicate gets another alternative that
  raises `Constraint_Error`, RM 5.4 (13).
* *Assertion policy.* The parser keeps the pragmas of the surrounding regions
  (`Policies`). An ignored assertion X becomes `True or else X`, so that its errors are
  still found. A subtype is checked according to the nearest declaration that specifies a
  predicate; if this one is checked, so are the predicates that it inherits, even if they
  were declared with `Ignore`. A policy given in a package specification does not apply
  to the body; GNAT does the same.
* The message of `pragma Assert` is now evaluated, if the check fails.

* *Rules.* `Check_Predicate` looks at the body of `S@Satisfies` before it is analyzed. A
  predicate of a discrete type is static if `Get_Predicate_Set` can calculate its values;
  so an expression that it does not know is rejected. `Depends_On_Variable` is careful in
  the other direction: it says True only for what is certainly not static.
* *Choices of `case`* are now checked (`Check_Choices`): static, different, no values that
  the selector cannot have, and none missing. Nothing is reported for a numeric selector
  that is not a name, because the base range is not known.
* A subtype *without* a predicate was never accepted as a choice of a `case`, only
  `S range L .. H`. It is replaced by its bounds now.
* *Choices were slow.* `when 1 | 2 | ... | 12` took more than 12 seconds, because `|` was
  resolved like an overloaded operator. `Visit_Choices` now visits the choices one by one.
* *Bounds that mention their own subtype.* The checks of a bound can contain the subtype
  itself, so `Has_Variable_Bounds` remembers which subtypes it is looking at.
* The result of `Unchecked_Conversion` is not checked, so that it can be invalid.
* An error in the first pass hides those of the second pass, so rules should be checked
  in the second one (`Check_Loop_Subtype`).

*Differences from GNAT 15*, where the RM seems to support what is done here:

* `for X in S range 1 .. 10` leaves out the values that do not satisfy the static
  predicate of S; GNAT goes through all of them.
* `Static_Predicate` and `Dynamic_Predicate` have separate policies; in GNAT, `Ignore`
  for one also turns off the other.
* `Swap (Arr (A))`, a view conversion of an array, is checked after the call.

*Known to be missing:*

* Function and entry calls with `out` parameters are not checked after the call.
* Predicates of the library other than those of `Big_Numbers`.
* Rule 25 for index constraints, slices with `S range L .. H`, entry families and the
  second and later indexes of an array type: the parser drops the subtype mark, or there
  is no place yet that looks at it. This is most of what B324002 still misses.
* Predicates of types that are not discrete are not checked to be static.
* RM 4.9: a static expression that violates a predicate (B490004) is not an error; the
  check fails at run time.
* Types that can't be copied: `S@Enforced` returns a copy.
* Choices of `case`, left over: the subtype of a generic formal `in out` object is not
  static (4.9(26)), but is taken as such (B54B02D); an incomplete coverage of a nonstatic
  integer subtype is not reported (B54B02C); and a character literal outside the subtype
  raises `Constraint_Error` even in a null range (C54A24B).
* `Dynamic_Predicate` of a private type that names a deferred constant can fail with "Object
  not yet assigned a location" (BD11002), and B324003 (formal types) is mostly missed.
* *Compiled code* (`compiled.py`): the tests of predicates give the same results as with the
  interpreter. `'First_Valid` was unknown with `-fold-case`: the names of new attributes must
  be added to `Note_Attribute_Spellings`.
