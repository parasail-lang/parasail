# Default initial conditions in strict Ada (RM 7.3.3)

See `ada_2022_gaps.md`. Plan of 2026-12-29, approved by the user the same day with
both recommendations of section 6. At the start the aspect gave the warning that it has no effect, and nothing was checked.

    type Stack is private
      with Default_Initial_Condition => Is_Empty (Stack);

The condition is tested for each object of the type that is initialized by default, after `Initialize`. It applies to
all descendants of the type as well, together with their own conditions, and with their own operations.

| Tests | Today |
|---|---|
| ACATS 4.2 | None; no test uses the aspect |
| New: C733002 (where objects are initialized), C733003 (descendants) | Fail: a check that should be made is not |
| New: C733004 (formal types, assertion policy) | Rejected: "cannot be specified for a formal type" |
| New: B733001 (legality) | Missed 10 of 12, and 2 extra errors |

The new tests and 32 objectives are in `Tests_RM_7_3_3` of ACATS_2Y (12bb57a). GNAT 15.1.2 and 16.2.0 pass
C733002. They make no check for `new T` if the access type is class-wide, reject the aspect for formal types, and accept
unknown discriminants; see `GNAT_Issues_RM_7_3_3_Default_Initial_Conditions.md` there. For the rest GNAT can be used to
compare results.

## 1. What there is to build on

The type invariants (`rm_7_3_2_type_invariants_plan.md`) have nearly everything:

* `T@Class_Invariant` is a generic package made by the parser. Its formal type is derived from T, so an instance for a
  descendant binds the expression to the operations of the descendant. That is just what 7.3.3 (4/5, 9/5) says.
* `Strict_Ada.Default_Test` gives the test for an object that is initialized by default, with all of its
  parts: components without a default expression, variants, arrays. It is used for object declarations, allocators and
  `<>`.
* `Is_Ignored` knows the assertion policy at the aspect.

**Trials.** With `Type_Invariant'Class` in place of the new aspect, our interpreter evaluates the functions as GNAT does for
`Default_Initial_Condition`: with overriding, two conditions, abstract types, components, protected objects,
instances and controlled types. These cases differ:

| | Case | Today, with an invariant |
|---|---|---|
| 1 | Untagged types and those derived from them | `'Class` isn't allowed, so there are no instances |
| 2 | A type that is derived directly in a subprogram, not in a package: `type W is new Pk.T with null record;` | No check. This is an error for invariants too |
| 3 | A private extension in a generic package whose parent is a formal type | No check; also an error for invariants |
| 4 | An object of a formal derived type, if the actual type is derived in a subprogram | No check, because of 2 |
| 5 | `(Pk.T with W => 3)`, where the ancestor part is a subtype mark | No check; question 1 |
| 6 | A condition of the formal type itself | Rejected |

`type W is new M.M with null record;` is rejected ("Type of object not defined"), with or without aspects. This turned out not to
depend on instances: a package has the same name as one of its types. It is recorded in `ada_2022_gaps.md`.

## 2. Approach

**Declarations.** For a type T with the aspect the parser declares

    T@Default_Condition                a generic package with Holds and Upheld, like T@Class_Invariant
    T@Default_Condition_Unchecked      if the policy is Ignore

in the same way as for `Type_Invariant'Class`. `Declare_Invariants` gets the kind of the condition as a parameter, so there is one
piece of code. The formal type is `new T with private` if T is tagged, else `new T`, and `limited` if T is.

**Which conditions apply to T.** Those of T and of all its ancestors, unless they are unchecked. Progenitors don't matter,
since an interface can't have the aspect.

* *Tagged types*: one instance for each condition, made where those for invariants are.
* *Untagged types*: there is only the instance for the type with the aspect itself. A descendant converts the object
  and calls the same function. By 9.a/5 the original operation is called even if it is overridden, so
  this gives the right result with less code.
* *Formal types*: the hidden function is declared after all formal parameters, because the condition can name them. The
  object is of the subtype `Element` in the instance, so the test looks for conditions on the way from there to
  the actual type.

**Tests.** `Invariant_Test` gets another parameter that says which conditions to add. `Default_Test` asks for both, all other callers
only for invariants. The flag `Has_Invariants` is joined by `Has_Default_Conditions`, so programs without the aspect cost
nothing, and which types have parts with a condition is remembered for each type.

| Alternative | |
|---|---|
| The mechanism of class-wide invariants, as above | Little new code; also corrects cases 2 and 3 for invariants. Recommended |
| Treat the aspect as an invariant of the type | Wrong: an invariant is also checked for parameters and results |
| A call at the end of the hidden default initialization of the type (`T@Init`) | One place, but `Initialize` is called later; and a component with a default expression would be tested as well |

## 3. Steps, with a commit after each

1. **Invariants in the cases 2 and 3**, with tests in `type_invariants`; the rejected `new M.M`.
2. **Declarations and rules**: the generic package, B733001 (all but the formal types). Our own check of 5/5, also for inherited
   unknown discriminants.
3. **Tests for tagged types**: C733002 for the controlled type, C733003 A to D and F; policies, C733004 D and E.
4. **Untagged types**: the rest of C733002 and C733003.
5. **Formal types**: C733004 A to C, the rest of B733001.
6. **Extension aggregates**, if question 1 is answered so.
7. The table of aspects (no more warning; the test `aspect_warnings/no_effect.adb` needs another aspect), notes, the round of
   checks: Ada2Y, also with shared generics, all of ACATS_2Y and a sample of the ACATS.

New topics in Ada2Y: `default_conditions` and `default_condition_errors`. The full ACATS and the compiled code are for the end of a major
task; this one is small, so they can wait for the next one.

## 4. Not planned

* *Extensions* of 11/5. GNAT accepts the aspect without a value, and `=> null` as in SPARK. Both stay errors.
* *Rules of Ada 202Y elsewhere*: internal calls in the condition of a protected type (9.5 (7.5/6)) and preelaborable
  initialization (10.2.1 (11.19/6)). `Preelaborable_Initialization` has a plan of its own, `rm_10_2_1_preelaboration_plan.md`.

## 5. Risks

* *Elaboration.* An object in the package itself is tested before the body of the function is elaborated: `Program_Error` by 3.11,
  as in GNAT. A program that runs today with the warning can fail.
* *Recursion.* A function that is called in the condition of T and has a local object of type T initialized by default never
  ends. The RM has the same problem.
* *Generic packages in generic units* (`T@Default_Condition` for a type in a generic package) are where case 3 fails, so step 1 comes
  first.

## 6. Questions (both decided as recommended, 2026-12-29)

1. **Extension aggregates with a subtype mark**, `(T with X => 1)`: is the condition of T tested for the ancestor part? The RM doesn't say it
   clearly; the components are initialized "as for an object of the ancestor type" (4.3.2 (7)), and `Initialize` is called
   (7.6 (11/2)). GNAT makes the test. **Recommended:** as GNAT. It is problem W1 of the tests, for the ARG.
2. **The run-time library.** The RM gives the containers, the text buffers and `Ada.Streams.Storage` such conditions, for example
   `Is_Empty (Holder)`. They can never be False (11.4.2 (23.4/6)), so a program can't see whether they are there, but each default
   initialization of a container would cost a call. **Recommended:** leave them out, with a comment. The one with a visible
   effect, `(raise Program_Error)` for an uninitialized reference, needs private reference types, which ours are not.

## 7. Results

All steps were made together and are one commit, since they touch the same functions. B733001 and C733002 to C733004 pass.
The components of the full type are reported in the aspect of a partial view by a check of its own, also for
`Type_Invariant'Class`, since the front end sees them everywhere in the visible part.

Found and corrected on the way, all older than this feature:

* The return object of an extended return statement was not tested after its default initialization, also not for
  type invariants (`type_invariants/return_objects.adb`).
* A box for several components of an array was evaluated once if the value was a declare expression.
* A call of a local function by a renaming, or by the name of a formal subprogram, in a block with its own frame got the wrong
  static link, and so wrong variables of the enclosing subprogram (`exceptions/renamed_in_handled_body.adb`).

Limits:

* In a generic unit, a type that is derived from a formal type with a condition uses the operations of the formal type in it,
  not those that it overrides.
* Inherited unknown discriminants are not reported for a formal derived type.
* A condition of a formal type can hardly use the object, since formal subprograms are not primitive operations; see problem W4 in
  `RM_7_3_3_Problems.md` of the tests.

Checks at 4690f87: Ada2Y, also with shared generics; 200 of 200 sampled ACATS tests; ACATS_2Y with 117 passed. The
full ACATS and compiled code were checked with the packages `Stable`, see section 6 of `ada_2022_gaps.md`.

GNAT differs from us in this: no test for some allocators, the text of the message, and the aspect for formal
types, which it rejects.
