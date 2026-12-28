# Ada 2022 features that strict Ada does not support

Survey of 2026-12-27, at 22c91f0. It was made with 164 small programs, one for
each feature, run with `a2xi`, and with GNAT 15.1.2 where GNAT knows the
feature. Only the interpreter was tried, not `a2xc.csh`. It does not cover every
rule of the RM. When a feature is done, move its line to "Done" at the end.

## Plans and tests

Each feature has a plan here, named after the subclause of the RM and the
feature, and tests in a directory with the same subclause in the repository
`~/Documents/AdaRapGroup/ACATS_2Y`:

| Feature | RM | Plan (`design/`) | Tests (`ACATS_2Y/`) |
|---|---|---|---|
| Delta aggregates | 4.3.4 | `rm_4_3_4_delta_aggregates_plan.md` | `Tests_RM_4_3_4` |
| Declare expressions | 4.5.9 | `rm_4_5_9_declare_expressions_plan.md` | `Tests_RM_4_5_9` |
| Atomic operations | C.6.1 to C.6.5 | `rm_c_6_atomic_operations_plan.md` | `Tests_RM_C_6` |
| Big numbers | A.5.5 to A.5.7 | `rm_a_5_big_numbers_plan.md` | `Tests_RM_A_5` |
| Container aggregates | 4.3.5 | `rm_4_3_5_container_aggregates_plan.md` | `Tests_RM_4_3_5` |
| Iterated array components | 4.3.3 | `rm_4_3_3_iterated_components_plan.md` | `Tests_RM_4_3_3` |
| User-defined literals | 4.2.1 | `rm_4_2_1_user_defined_literals_plan.md` | `Tests_RM_4_2_1` |
| Image attributes, text buffers | 4.10, A.4.12 | `rm_4_10_image_attributes_plan.md` | `Tests_RM_4_10`, `Tests_RM_A_4_12` |
| Nonblocking | 9.5 | `rm_9_5_nonblocking_plan.md` | `Tests_RM_9_5` |
| Conflict checks | 9.10.1 | `rm_9_10_1_conflict_checks_plan.md` | `Tests_RM_9_10_1` |
| Parallel loops | 5.5, 5.5.1, 5.5.2 | `rm_5_5_parallel_loops_plan.md` | `Tests_RM_5_5` |
| Reductions | 4.5.10 | `rm_4_5_10_reductions_plan.md` | `Tests_RM_4_5_10` |

Two older plans have other names: `procedural_iterators_plan.md` goes with
`Tests_RM_5_5_3`, and `global_aspects_plan.md` with `Tests_RM_6_1_2`.

## Rejected at compile time

| Area | What fails |
|---|---|
| Renaming | `M renames Named_Number;`, and a renaming of a slice of a variable outside a declare expression ("Not yet supported") |
| Conditional expressions | `(if B then Square'(...) else Oblong'(...))` where `Shape'Class` is expected: the branches have different specific types |
| Static expression functions | As the bound of a type. In a named number or a case choice they work |
| Generic formals | `type T is private or use Integer` |
| Nonreturning functions | A body with `return raise ...`; the expression function works |
| Attributes | `'Enum_Rep`, `'Enum_Val`, `'Nonblocking`, `'Preelaborable_Initialization` |
| Conventions | `C_Variadic_n` |

## Accepted, but without effect

These are worse, since nothing tells the user.

* `Pre` and `Post` of an access-to-subprogram type, and `Pre` of a formal
  subprogram (`Pre` of a subprogram and `Post` of a generic one do work).
* `Default_Initial_Condition` and `Stable_Properties`.
* `Object_Size` of a subtype.
* **An unknown aspect**, such as `Bogus_Aspect => 3`, is accepted, which hides
  every gap of this kind. A warning for each aspect that has no effect would
  be the best remedy.

`X.all'Old` in the dependent expression of a postcondition is evaluated on entry
even if the condition, known on entry, is False, and can raise
`Constraint_Error`. That is our reading of 6.1.1; GNAT rejects the test program.

## Missing in the library

* `Ada.Containers.Bounded_Indefinite_Holders`, `Ada.Directories.Hierarchical_File_Names`.
* In the containers: the nested package `Stable`,
  `Tampering_With_Cursors_Prohibited`, and the operations with both a container
  and a cursor.

## Found on the way, older than Ada 2022

* `Type_Invariant` is never checked; it needs a plan. `Static_Predicate` and
  `Dynamic_Predicate` are checked since 2026-12-27; what is still missing is listed in
  `rm_3_2_4_predicates_plan.md`, section 6.
* For a private type or a record type, no error is reported for a range constraint, the
  value of a number declaration, a conversion to or from an integer, or a membership test
  with a range.
* `C + 1` is accepted for a value C of an enumeration type.
* A constant as the actual for an `in out` parameter is reported only if there are
  no other errors, since that check is made when code is generated.
* `'Access` of a protected subprogram.
* `N := L`, where N is a stand-alone variable of an anonymous access type, raises
  `Storage_Error` when code is generated.
* An aspect before `is null`, `procedure P with A is null;`, is accepted.
* C452A01 of the ACATS gets as far as an unhandled exception in `Finish_Global_Constants` of
  the dynamic phase, and then the process hangs.
* Synchronized interfaces, and quantified expressions over containers.
* `pragma Import` is rejected, but the *aspect* `Import` is accepted, and the call
  then overflows the stack.
* An assignment to a component of a variant that does not exist does not raise
  `Constraint_Error`. In a delta aggregate it does.
* The components of a private type are visible outside its package.
* `F (X).C`, where F returns an object with controlled parts: the result is
  never finalized.
* `T'(F)`, where F is a function, a declare expression or a conditional expression, as the
  initial value of a class-wide object: `Constraint_Error` in the interpreter.
* A call that gets its tag from the context (3.9.2(18)) uses the tag of the declared type.
* `use Big_Integers;`, with the simple name of a sibling, has no effect in the body of a
  child unit, and an inherited subprogram is visible only with a use clause for its unit.
* The actual type of a generic is not compared with the kind of the formal type
  (`range <>`, `mod <>`) nor with its aspect `Atomic`; `aliased` is not required of an
  actual parameter for an `aliased` formal parameter.
* Parameters of an imported function are not checked against their range.
* Signed arithmetic is done in 64 bits: exceeding a smaller base range is not detected.
* For a formal type T, `T'Base'Last` is the same as `T'Last`.
* Named numbers and static expressions of type universal_real are 64-bit floats, not
  exact: with `Tenth : constant := 0.1;`, `Tenth + 0.2 = 0.3` is False.
* Missing units: the bounded containers, `Indefinite_Holders`, `Ada.Command_Line`,
  `Ada.Wide_Text_IO`, `Ada.Calendar.Formatting`, `Ada.Directories`, `System.Multiprocessors`, `System.Storage_Pools.Subpools`.

## What works

`@`; `[...]` for arrays, also empty; `for I in` components; `'Reduce` over arrays
and ranges, with filters; filters in loops over arrays and ranges; `parallel` loops
and blocks; procedural iterators; `Global`; renaming without a type; `'Image` of
an object of a scalar type; `'Index` in the contract of an entry; aspects of
parameters; `Discrete_Random.Random` with bounds.

## Done

* Declare expressions (4.5.9), 2026-12-27, and with them the renaming of a
  function result, a conversion and a slice of a constant (8.5.1).
* Delta aggregates (4.3.4), 2026-12-27, for records and arrays.
* `System.Atomic_Operations.*` (C.6.1 to C.6.5), 2026-12-27.
* User-defined literals (4.2.1), 2026-12-27.
* `Ada.Numerics.Big_Numbers.*` (A.5.5 to A.5.7), 2026-12-27.
* Predicates (3.2.4), 2026-12-27; not a gap of Ada 2022, but found by the survey.
* Container aggregates (4.3.5), 2026-12-27, for user-defined types and the containers of
  the library.
* Iterated array components (4.3.3), 2026-12-27: several choices, `others` and iterators.
  The survey's filters over containers (`for E of Vector when ...`) work as well.
* Image attributes of all types, `Put_Image`, `Ada.Strings.Text_Buffers`, `UTF_Encoding` and
  `S'Mod` (4.10, A.4.12), 2026-12-27.
* `Nonblocking` (9.5), 2026-12-27, also in the run-time library.
* `Conflict_Check_Policy` and `Parallel_Calls` (9.10.1), 2026-12-27. The default policy makes
  programs illegal that were accepted before; the plan tells what is not checked.
* Parallel loops (5.5 to 5.5.2), 2026-12-27: chunk specifications, chunk parameters and
  `Parallel_Iterator`.
* Reductions (4.5.10), 2026-12-27, over arrays, containers and value sequences, also in
  parallel. An accumulator of a limited type is not reported.
