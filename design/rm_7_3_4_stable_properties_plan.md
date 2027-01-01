# Stable properties in strict Ada (RM 7.3.4)

See `ada_2022_gaps.md`. **Implemented on 2026-12-31**, with both recommendations of section 6; section 7 has the results. Sections 1 to 6
are the plan as it was approved. Before this work the aspect only gave the warning that it has no effect.

    type Tank is private
      with Stable_Properties => (Capacity, Is_Open);

After a call of a primitive subprogram, `Capacity (T) = Capacity (T)'Old` and the same for `Is_Open` have to be True, unless the function occurs
in the postcondition of the subprogram. A subprogram can have the aspect as well, to replace the list, or to leave out some of it with `not`.
`Stable_Properties'Class` does the same with the class-wide postcondition, which descendants inherit.

| Tests | Today |
|---|---|
| ACATS 4.2 | None; no test uses the aspect |
| New: C734001 (which checks are made), C734002 (class-wide, derived types) | Fail, but only where a check is missing: 11 and 10 messages |
| New: B734001 (legality) | Missed 20 of 22, no extra errors |

The new tests and 40 objectives are in `Tests_RM_7_3_4` of ACATS_2Y (29b47e2). GNAT 15.1.2 and 16.2.0 have the aspect, but reject it
for all private types, and get seven other rules wrong; see `GNAT_Issues_RM_7_3_4_Stable_Properties.md` there. So GNAT helps only in part
to compare results.

## 1. What there is to build on

The checks are postconditions, and the work on `Post'Class` (`rm_6_1_1_class_wide_contracts_plan.md`) has all that is needed for these:

* `Second_Pass` of an operation adds tests to `Postconditions` (`Add_Test`), and `Strict_Ada.Class_Contract` finds those of the
  operations that are overridden, also abstract ones and null procedures.
* `For_Descendant` binds an inherited expression to the functions of the descendant.
* `'Old` of a function call works, and in class-wide postconditions keeps the tag.
* The parser knows the assertion policy at each subprogram (`Unless_Ignored`).
* `Inherited_Interface_Operations` shows how to add declarations to a package after its first pass.

**Trials** with checks written by hand (`Post => F (X) in F (X)'Old`, the same with `Post'Class`, and an overriding subprogram that only calls the inherited one)
gave the right results, also with dispatching calls, with one exception:

* `X in Y` uses the user's `"="` for an integer type; it must be the predefined one if the type is not a record type (4.5.2 (28.1/5)). This is
  an error of membership tests in general.

## 2. Approach

**Parser.** The syntax is accepted already. `T@Stable` and `T@Stable_Class`, hidden declarations, keep the lists of names for a type, like
the other aspects of types that the semantic phase needs. The aspects of a subprogram stay in `Operation.Aspects`, and a mark tells
that the policy for `Post` or `Post'Class` is `Ignore` there. The place where the aspect is allowed is checked here too, as for `Pre'Class`.
A flag `Has_Stable_Properties` says that the program uses the aspect, so that others pay nothing.

**Resolution.** The names are resolved at the end of the declarations of the package. `Stable_Functions (T, Is_Class)` looks for a function with one
parameter of the type T or of a class that covers T; there has to be exactly one. This is where nearly all legality rules are checked.

**Checks.** For a primitive subprogram S and each parameter P of the type T, not `out`, unless S is a stable property function of T or has `Global => null` and P has mode `in`:

* *Specific:* `F (P) in F (P)'Old` is added to `Postconditions` for each function F of S that doesn't occur in its `Post`. A membership test has just the
  equality that (30/5) asks for. Not for abstract subprograms and null procedures.
* *Class-wide:* the same expression becomes part of what `Class_Expression` returns for S. The rest, that is inheritance, abstract subprograms and
  overridden functions, is then done by `Class_Contract`. F is left out if it occurs in the `Post'Class` of S or of an operation that S overrides.

"Occurs" means that a name in the expression denotes F, not that it has the same spelling.

**Inherited subprograms** (29.c/5). If a derived type has properties of its own, then the subprograms that it inherits have to be checked for them. For each one that is not overridden,
the front end declares a subprogram that calls the inherited one and has the checks. It is in the descriptor of the type, so dispatching calls reach it. This is needed only for a
derived type that has the aspect.

| Alternative for inherited subprograms | |
|---|---|
| A declared wrapper, as above | Also right for dispatching calls. Recommended |
| Checks at the place of the call | Not possible for dispatching calls |
| Leave it out, as GNAT does | Simplest, but a check that the RM requires is missing |

## 3. Steps, with a commit after each

1. **Membership tests** with the predefined equality for types that aren't record types.
2. **Declarations and rules**: the hidden declarations, resolution, all of B734001 but the renamings.
3. **Specific properties**: C734001.
4. **Class-wide properties**: C734002 A to F. The legality rules of 6.1.1 for abstract types (17.2, 18.2) see the enhanced postconditions, so `Check_Class_Contracts` needs a look.
5. **Inherited subprograms**: C734002 G and H.
6. **Renamings** (17/5), the rest of B734001; the warning of question 1.
7. The table of aspects (no more warning; `aspect_warnings` needs another example), notes, and the round of checks.

New topics in Ada2Y: `stable_properties` and `stable_property_errors`. After each step: all of Ada2Y and ACATS_2Y and a sample of ACATS 4.2.
The full ACATS, the six suites and compiled code can wait for the end of the next major task, unless step 5 changes more than expected.

## 4. Not planned

* *The run-time library.* The RM gives the containers such aspects, for example `(Length, Capacity, ...)` for `Vector`. The checks can never fail in a correct
  library (11.4.2 (23.4/6)) and would cost several calls for each operation. This follows the decision about `Default_Initial_Condition`.
* *`Stable_Properties => Size`*, without parentheses. GNAT accepts it, but the RM asks for the syntax of an aggregate (3/5).

## 5. Risks

* *Programs that run today can fail*, since the aspect had no effect.
* *Cost.* Each call of a primitive function without `Global => null` calls every property function twice, as the RM says. Only types with the aspect are concerned.
* *Wrappers* change which declaration a name denotes. Messages, `overriding` and the rules for `Pre'Class` have to treat the subprogram as inherited still.
  This is the reason for a step of its own.

## 6. Questions for the user

1. **Infinite recursion.** Take `Is_Empty` as the property and `function Is_Empty (X : T) return Boolean is (Length (X) = 0)`, where `Length` is
   primitive too, but not a property. By the RM the postcondition of `Length` calls `Is_Empty`, which calls `Length`, and so on without end; GNAT and we (tried
   by hand) raise `Storage_Error`. It is problem W1 for the ARG. *Recommended:* follow the RM, with a warning when a property function directly calls such a function, which
   suggests `Global => null` or `Stable_Properties => (not Is_Empty)`. The alternative is to make no checks while a property is evaluated; that departs
   from the RM and needs a flag for each task at run time.
2. **Inherited subprograms** (step 5): *recommended:* do it, since the RM requires it, though GNAT does not have it.

Both recommendations were accepted.

## 7. Results

The code is in `semantics/psc-trees-semantics-stable_properties.ad[sb]`.

| Step | Commit | Remarks |
|---|---|---|
| 1 | 654626f | `X in Y` uses the predefined equality unless the type is a record type |
| 2 | cece031 | Errors are reported at the names in the aspect; topic `stable_property_errors` |
| 3, 4 | a4acf83 | `Specific_Test`, `Class_Wide_Test`; topic `stable_properties` |
| 5, 6 | 23ea9a0 | `Inherited_Operations`, `Check_Renaming`, `Check_Recursion` |

C734001, C734002 and B734001 pass, 138 tests of ACATS_2Y in all, and the 95 topics of Ada2Y. Random samples of ACATS 4.2 (200 tests each, seeds 72 and 73)
lost none: CXAG002 ran out of time under load, and passed when repeated. The full ACATS, the six language suites and compiled code have
not been run since `Bounded_Indefinite_Holders`; they are due at the end of the next major task.

**Class-wide contracts**, three corrections that don't depend on the aspect (`class_wide_contracts/class_wide_functions.adb`):

* A function with a class-wide parameter in an inherited `Pre'Class` or `Post'Class` was "not visible" if the operation was inherited in another package.
* A parameter of an abstract type was not accepted for a parameter of the class of an ancestor.
* `Dispatch_To_Abstract`: a null procedure of an interface can have a class-wide postcondition that calls an abstract function. The parameter
  becomes `T'Class (P)` in such a call.

**Inherited subprograms.** `Inherited_Operations` adds the wrappers after the first pass of the declarations, with `Operation.Is_Inherited`.

* A subprogram gets one only if it has a parameter to check. A property function of the type gets none.
* A subprogram that the private part overrides is recognized by its name and the number of its parameters, since the private part is analyzed later. If the
  private part overrides only one of two homonyms with as many parameters, then the other one isn't checked.
* No wrapper: a tagged type with a controlling result (it must be overridden), and a controlling access parameter (which is not of the type T).
* The policy that counts is the one at the declaration of the derived type.

**Renamings.** The rule (17/5) is applied only to types with stable properties. Read literally, it forbids every primitive renaming of a
subprogram that isn't primitive, for any type.

**The recursion warning** looks at direct calls in the body of a property function only, and does not see calls through other subprograms. It also comes if the
call is in a branch that ends the recursion.

**Not done** (also in section 4 of `ada_2022_gaps.md`): inherited subprograms of a type that is derived directly in the declarative part of a
subprogram or block; types of tasks and protected objects.
