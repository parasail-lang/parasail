# Type invariants in strict Ada (RM 7.3.2)

Plan of 2026-12-28, for `Type_Invariant` and `Type_Invariant'Class`. *To be reviewed; nothing is
implemented.* Section 6 has the questions. Today both aspects give the warning that they have no
effect, and nothing is checked.

| Tests | Today |
|---|---|
| ACATS C732001, C732A01, C732A02, C732C01 | Fail: a check that should be made is not |
| C732B01 | Ends with an exception in the support package (`component of a null object`) |
| C732002, C732B02 | Rejected for other reasons, see section 4 |
| B732001, B732C01, B732C02 | Missed 8 of 8; 16 of 29; 18 of 32 |
| New: C732004 | Rejected for other reasons, see section 4 |
| New: C732005, C732006 | Fail: a check that should be made is not |
| New: B732002 | Missed 3 of 3 |

The new tests and their objectives are in `Tests_RM_7_3_2` of ACATS_2Y. GNAT 15 fails all four:
it makes no check for protected operations, entries, instances, nested packages, allocators,
`<>`, `'Read` and `'Input` (V1 in the problems file). So GNAT can be used to compare results only
in part, and the text of the RM decides.

## 1. What there is to build on

* *Predicates* (`rm_3_2_4_predicates_plan.md`): hidden functions next to the type, which are
  resolved where the aspect is, can refer to later declarations, and know the assertion policy.
  `Strict_Ada.Checked` is called where a value is converted to a subtype, and `Default_Object`
  where one is initialized by default.
* *Postconditions*: `Declare_Operation` attaches them to the declaration, and the body evaluates
  them at its normal end, with `F'Result`. This also works for expression functions and null
  procedures, for calls through access values and for dispatching calls, and there is no check
  after an exception. That is what 15/5 and 23/3 ask for.
* *`'Image`* and streams already have code that goes through the parts of a type.

Not there yet:

* `Post'Class` is taken as `Post`: a probe shows that an overriding operation is not checked, and
  that an inherited one uses the functions of the ancestor. So class-wide invariants can't be
  built on it.
* `Pre` and `Post` of entries and protected operations have no effect.
* Private declarations that come before the full type are moved to the visible part
  (`Complete_Private_Types`), so an operation does not know that it is private.

## 2. Approach

**Declarations.** For a type T with invariants the parser declares, as for predicates,

    function T@Holds (@V : T) return Boolean               --  Type_Invariant
    function T@Class_Holds (@V : T'Class) return Boolean   --  Type_Invariant'Class
    T@Invariant_Unchecked                                  --  policy Ignore at the aspect

In the second function the current instance is class-wide. So the calls in it dispatch to the
operations of the descendant (22.1/4), and a call of an operation that is not primitive does not
resolve, as 5/6 demands.

**Which invariants apply to T.** `T@Holds` of T itself, and `A@Class_Holds` of T and of each
ancestor or progenitor A of T, unless they are unchecked. Each has its own policy (21/4).

**Parts.** `Strict_Ada.Invariants_Hold (Value, Sym)` returns the test for all parts of a value: the
value itself, components of records (with the condition of a variant), and `for all` over arrays.
It ignores privacy (19.a), uses the nominal type only, and returns null for a type without such
parts, which is remembered for each type. Then nothing is generated, so programs without
invariants cost nothing.

**Boundary entities.** When the declaration of an operation is analyzed, each parameter and the
result is looked at (15/5 to 19/5). For a type T with an invariant, the operation is a boundary
entity if it is declared within the immediate scope of T, and every declaration between it and the
scope of T is in a visible part, or if it is an instance of such a generic. The parser marks the
operations of private parts, because their place is lost. The tests are then added to the
postcondition of the operation, with another message.

**Other places.** Default initialization in `Default_Object`; conversions to T and view
conversions in `Checked` and `With_Copy_Back`; deferred constants at the full declaration;
`'Read` and `'Input` in the hidden stream procedures.

| Alternative | |
|---|---|
| Tests in the postcondition of the called operation, as above | One place, also right for dispatching and indirect calls. Recommended |
| Tests after each call | Wrong for calls through access values (23/3); much more code |
| A new instruction of the virtual machine that checks all parts at run time | The type descriptors don't know the nominal type or visibility; and the files belong to the work on finalization |

## 3. Work

Each step is a commit, with its tests in `testsuite/Ada2Y/type_invariants` or
`type_invariant_errors`.

1. *Declarations and rules.* The hidden functions; an expression that is not boolean; which types
   may have the aspects (abstract, untagged, not private); 5/6. For B732001, B732C01, B732C02 and the
   first half of B732002.
2. *Specific invariants, main cases.* Default initialization; `in out` and `out` parameters, `in`
   parameters of procedures, results; private operations; nested and child packages.
   For C732A01, C732C01, C732004 A, B, D.
3. *Parts and access values.* Components, arrays, variants; access parameters and results.
   For C732A02, C732B01, C732B02, C732004 C.
4. *Class-wide invariants.* Descendants, interfaces, inherited subprograms, view conversions,
   conversions to `T'Class` within the scope. For C732001, C732002, C732006.
5. *Conversions, deferred constants, streams.* For C732005.
6. *Protected operations, entries and task entries; instances.* For C732004 D, E. The same work
   makes `Pre` and `Post` of these possible (question 3).
7. *Rule 6.1/5*, for B732002_1.
8. The table of aspects (no more warning), the suites, a sample of the ACATS and all of ACATS_2Y;
   notes, and the full ACATS at the end. Compiled code when the work on finalization is finished.

Steps 1 to 4 are what most programs need.

## 4. Other errors that are in the way

Found while the tests were written. Each gets a test and a commit of its own before the step that
needs it. The causes have not been looked at yet.

| Error | Needed for |
|---|---|
| A protected entry with an `in out` parameter of a private type of the same package: `Box@Do_Requeue@pass` is not resolved | C732004, step 6 |
| `F.all (X, 2)`, where F is a function without parameters that returns an access-to-subprogram value, is taken as `F (X, 2)` | C732004 |
| `C732002_Places.Inner.Init`, a function that an extension in a nested package inherits, is not declared there | C732002 |
| C732B02 line 83: the result of a function as the initial value of an access object is not resolved | C732B02 |
| C732B01: `component of a null object` in the predicate of the support package | C732B01 |
| An `in out` or `out` parameter of a scalar type is changed in the caller although the call raised an exception (6.2, 6.4.1, and 22/3 here) | C732004 H |

The last one is not about invariants; it concerns every exception in a subprogram that has already
assigned to such a parameter. If it needs a
change in the virtual machine, it is to be agreed with the work on finalization.

## 5. Risks

* *Recursion.* A public function with a result of type T that is called in the invariant of T is
  checked itself, without end. The RM has the same problem (19.b); GNAT too. A warning for a
  direct call would be possible.
* *Elaboration.* Default initialization in the package specification calls the function of the
  invariant before its body is elaborated: `Program_Error` by 3.11, so programs that run today can
  fail.
* *Speed.* All parts of an array are checked at each call. This is what the RM says.
* *Files of the finalization work.* The plan needs none of them, except perhaps for step 6 and the
  scalar parameters.

## 6. Questions for the review

1. *Dispatching in class-wide invariants.* 22.1/4 binds the calls to the operations of the type T1
   that is checked. The proposal dispatches on the tag. The two differ only if an object of T1 is a
   view of an extension that overrides these operations; then the operations of the extension are
   called. Is this acceptable? The alternative is a copy of the expression for each descendant.
2. *Default policy.* Invariants are checked if no `Assertion_Policy` is given, as `Pre`, `Post` and
   predicates are. GNAT needs `-gnata`.
3. *Pre and Post of entries and protected subprograms.* Step 6 makes most of this work. Should it be
   done at the same time, rather than later as number 14 of the gaps?
4. *`Pre'Class` and `Post'Class`* are wrong today (6.1.1), without any message. They could use the
   functions of step 4. Should they follow directly after the invariants?
