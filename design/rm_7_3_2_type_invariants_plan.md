# Type invariants in strict Ada (RM 7.3.2)

Plan of 2026-12-28, for `Type_Invariant` and `Type_Invariant'Class`. Approved the same day; section 6 has
the decisions, and "Progress and notes" what was done. At the start both aspects gave the warning that they have no
effect, and nothing was checked.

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
    T@Invariant_Unchecked                                  --  policy Ignore at the aspect

For `Type_Invariant'Class` the expression itself is kept. Each nonabstract descendant T1 gets a
function `T1@Class_Holds` with a copy of it, whose parameter has type T1 and whose names are
resolved as at the place of the aspect, except for the primitive operations of T, which are those of
T1 (22.1/4). To find violations of 5/6, the expression is also resolved for T.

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

## 6. Decisions of the user (2026-12-28)

1. *Calls in class-wide invariants* are bound to the operations of the type that is checked, as
   22.1/4 says, with a copy of the expression for each descendant. The difference from
   dispatching is small, but could be very confusing.
2. *Default policy.* A switch on the command line sets the default `Assertion_Policy`, like `-gnata`
   of GNAT. Without it, the default is `Check` for the interpreter and `Ignore` for the compiler.
3. *`Pre` and `Post` of entries and protected subprograms* are done in step 6.
4. *`Pre'Class` and `Post'Class`* follow directly after the invariants, with the same mechanism.

## Progress and notes

**The switch (done).** `-assertions check|ignore` for `a2xi` and `-A` for
`a2xc.csh` set the default assertion policy.

**Step 1 (done).** The parser declares hidden functions for each invariant:
`T@Holds` and `T@Upheld` (which raises the exception), and for a class-wide
invariant a generic package `T@Class_Invariant` with the same functions. Its
formal type is derived from `T`, so that an instance for a descendant binds the
expression to the operations of the descendant, as the RM requires.

**Step 2 (done, except as noted below).**
- `Strict_Ada.Boundary_Test` gives the test for the result and the parameters of
  an operation in the visible part of a package. `Analyze_Operation` adds it to
  the postcondition of the operation. `Tree.Place` tells in which part of its
  package an item was declared, since the private part is merged later.
- `Strict_Ada.Default_Test` gives the test for an object that is initialized by
  default. It is a `Post_Annotation` of the object with `Is_Check` set, so that
  code is generated for it. For allocators and `<>` see `Upheld_Default`.
- Tests of parts and of designated objects are already generated (step 3); they
  still need their own tests.
- GNAT differs from the RM in three cases of our tests: it doesn't check
  operations of a package nested in the visible part, nor default values of
  allocators, nor those of components given by `<>`.

**Step 3 (done).** Parts of parameters and results, and objects designated by
parameters and results of named and anonymous access types. C732A01, C732A02,
C732B01, C732B02 and C732C01 pass. These older errors were in the way:
- A result of an anonymous access type can now be used where a named access type
  is expected.
- `F'Result.C` in a postcondition was not resolved.
- A postcondition of a procedure that has only `in` parameters was checked on
  entry, because ParaSail takes such a condition for a precondition. It now gets
  the condition `True'Old`, which marks it as a postcondition.
- The object that holds the discriminants of a constraint was checked against
  the predicate of the type.
- A record with discriminants and a component of a private type of the same
  local package was rejected (`T@Init_From` was placed before `T@Init`).

**Step 4 (done).** Class-wide invariants.
- `Strict_Ada.Invariant_Instances` makes, for each nonabstract tagged type `T`,
  an instance `T@Class_Holds_<n>` of `A@Class_Invariant` for `T` itself and for
  each ancestor or progenitor `A` that has a checked class-wide invariant. It is
  called next to `Inherited_Interface_Operations`, after the first pass over the
  declarations of a package. `Invariant_Test` calls `Upheld` of each instance.
- `Applies` in `Boundary_Test` has the rules 8.3 to 8.5: an operation in the
  private part counts if it is primitive and overrides an inherited operation
  that is visible; for a record extension only primitive operations count.
  `T@Partial_View` marks a tagged private type or a private extension.
- The nominal type decides about the checks. A parameter of type `T'Class` gets
  only those of `T`.
- An error in the expression can be explained twice, since the expression is
  analyzed in the generic package and in an instance. It is counted once.
- `Pkg.F`, where `F` is an inherited function without parameters, was not
  resolved (C732002).
- C732002 and C732006 pass.

**Step 5 (done).** Conversions, deferred constants and streams. C732001 and
C732005 pass.
- `Invocation.Tree.Is_View` marks a conversion that is used as a variable: the
  target of an assignment, a parameter or the prefix of a procedure call, a
  renamed object (`Strict_Ada.Mark_Views`). Such a conversion cannot be replaced
  by a declare expression. Others become `declare V := T (X); <test> begin V`,
  see `Upheld_Conversion`.
- For a call statement, `With_Copy_Back` adds the tests before the call (11/3 and
  20.1/4) and after it (12/3, 14/3, and for operations that a type inherits, since
  their bodies only know the parent type). `With_Invariant_Check` does this for
  `A (X) := ...` and `T'Read (S, X)`.
- `T@Private_Extension` tells whether an inherited operation can be visible
  outside. Otherwise calls within the scope of the type are not checked.
- `Place = Deferred_Constant` marks the full declaration of such a constant.
- Not done: the check when a dispatching call reaches an operation that the type
  of the object inherits without overriding it, the one for an implicit conversion
  to a class-wide type, and those of `in out` parameters of a function that is
  called with a view conversion. They would need a wrapper for each inherited
  operation.
- GNAT differs from the RM: it checks a view conversion within the scope of the
  type, and does not check after an assignment to a view two levels up, deferred
  constants, `'Read` and `'Input`.
- Corrected for predicates, found on the way: `T (X)` as a variable was rejected if
  tagged type `T` has a predicate, and an extension of such a type lost the values
  of its new components, or its aggregates were rejected.

**Step 6 (done).** Protected operations, entries and instances; `Pre` and `Post`
of entries and protected subprograms. C732004 passes.
- The parser makes several operations from a protected subprogram or an entry.
  Its postcondition and the invariant test belong to `Unit@Body@name`, which is
  executed within the protected action, and its precondition to `Unit@Op@name`,
  which is executed by the caller before the action. For a task entry they
  belong to the procedure made from the accept statement, which finds them by
  its `Accepted_Entry`.
- In a postcondition `F (X)` is an internal call if `F` is a function of the
  same protected unit, and a discriminant is that of the current instance
  (`Set_Internal_Calls`). RM 6.1.1 does not allow internal calls in a
  precondition of a protected operation. That is not reported as such: the name
  is just not found.
- The checks are made before the end of the rendezvous, so a failed check is an
  exception in the task as well as in the caller. GNAT checks after it, and only
  the caller gets the exception. "Raised at the point of the call" (6.1.1 (36/3))
  can be read either way.
- The operations of an instance count if the generic unit is visible in the
  package of the type (8.1/5), wherever the instance is
  (`Module.Tree.Generic_Place`). An instance within the package counts by its own
  place, and what is declared in a package of the body never counts.
- GNAT checks neither protected operations and entries nor instances that are
  outside the package.
- Corrected on the way: `F.all (X, 2)`, where `F` is a function without
  parameters, was taken as `F (X, 2)`; an entry with a parameter of a private type
  of the same package was rejected if the package was in a subprogram.
- Not done: a scalar `in out` parameter keeps its new value in the caller if the
  check fails.

**Step 7 (done).** Rule 6.1/5, `Strict_Ada.Check_Inherited_Private`. B732002 passes,
and with it all of the tests for 7.3.2.
- The check follows the first pass over a package, when the private operations that
  are declared so far are exactly the visible ones. The errors are reported in
  the second pass (`Report_Late_Errors`), since otherwise the second pass would
  not take place.
- An operation that overrides a visible one, and an expression function that
  completes one, are not private operations. The assertion policy has no effect
  on this rule.
- GNAT reports only extensions in a package of the body, not those in a package of
  the private part.

**Components by their simple name** in an invariant or a predicate, RM 13.1.1 (12):
the parser replaces component `C` of type `T` by `T.C` (`Bind_Components`), before
`T` is replaced by the value that is tested. Before, the name of an outer object
won, or the interpreter failed with an internal error (ACATS CD11001). Not done:
components that an extension inherits, which the parser does not know (`T.C`
works), and an iterator with the same name as a component. Test
`type_invariants/component_names.adb`.

**Corrected: calls of functions that are generated later.** The level of an
operation was only set when its code was generated. A call that was generated
before that used level 0, so the static link was wrong. If the callee used a
variable of a package that is local to a subprogram, the result was "erroneous
memory access". Now `Set_Levels` in `psc-trees-semantics-dynamic.adb` sets the
levels of all operations of a local package before the code of the package is
generated, and the declaration of an operation sets the level of its body. An
assertion checks that the level is the same later on. Tests
`type_invariants/later_functions.adb` and `predicates/package_state.adb`.

**A rare failure.** `user_defined_literals` once ended with "Large object has null
region chunk". It did not happen again in 170 runs, with or without this work.

**Full ACATS 4.2, 2026-12-28**, compared with the run after the reductions: 21 tests
of the C classes and 13 of the B classes newly pass, most of them for invariants and
contracts. No test that passed fails now, except for C954017, which times out now and
then. Two crashes that the run showed are corrected: an aggregate qualified with a
class-wide type (B430001, endless recursion), and CD11001. C371001 is no longer
rejected, but a check of a discriminant is missing in it.

**Compiled code, 2026-12-28.** This was the first check since 7f64039, so it covers all
Ada 2022 features since then. `compiled.py`: 193 programs do the same as with the
interpreter, 75 are skipped, 5 differ:
- `aspect_warnings/{no_effect,unknown}` and `user_defined_literal_errors/aspects`: the
  expected output has messages of the front end;
- `tasks/overflow_with_task`: known, there is no stack check in compiled code;
- `tasks/divide_and_conquer`: a rare race, see below.

`descriptors.py` finds no difference. Corrected on the way:
- The front end did not find names such as `Ada.Strings.Text_Buffers` if their first
  use was in lower case, as in the list of all units that `a2xc.csh -b1` makes.
- `ada_rts.o` had no units for wide strings, which images need.
- A lambda within a declare expression (nested iterated component associations) was
  rejected by the compiler, since `Produces_Nested_Block` was true for the
  declare expression.
- A failed check in a protected action left the object locked, because it is not
  `Raised_In_Program` in compiled code (`Run` in `psc-interpreter-tasking.adb`).

*The race:* compiled `divide_and_conquer`, 10 at a time, prints `FALSE` in 14 of 2000
runs. With ce71dfe, before this branch is merged, it is 18 of 2000, one with "erroneous
memory access". The cause is not known.
