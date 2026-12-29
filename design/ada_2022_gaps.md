# Ada 2022 features in strict Ada: what is done, and what remains

The survey of 2026-12-27, at 22c91f0, was made with 164 small programs, one for
each feature, run with `a2xi`, and with GNAT 15.1.2 where GNAT knows the
feature. It does not cover every rule of the RM. The gaps in sections 2 and 3 were
tried again on 2026-12-28, at 594ea74, and the note was rearranged then.

`stt/work` at e26c087 was merged into `stt/ada2022` on 2026-12-29. This brought the privacy of private
types (their components, literals and predefined operators are not visible outside the package), the
reports about premature uses of private types and deferred constants, and renamings of predefined
operators such as `Ada.Calendar.">"`. An image shows the components of a private type nevertheless:
the trees that the front end makes for it have `Sees_Full_View`.

Everything in section 1 is on the branch `stt/ada2022` only, except for the first
five rows, which are on `stt/work` as well. Only the interpreter was tried for the
others, not `a2xc.csh`: that waits for finalization in compiled code.

## 1. Implemented since the survey

Each feature has a plan here in `design/`, named after the subclause of the RM and
the feature, and tests in a directory with the same subclause in the repository
`~/Documents/AdaRapGroup/ACATS_2Y`. The plans tell what is not covered.

| Feature | RM | Plan | Tests | Notes |
|---|---|---|---|---|
| Declare expressions | 4.5.9 | `rm_4_5_9_declare_expressions_plan.md` | `Tests_RM_4_5_9` | also renaming of a function result, a conversion, and a slice of a constant (8.5.1) |
| Delta aggregates | 4.3.4 | `rm_4_3_4_delta_aggregates_plan.md` | `Tests_RM_4_3_4` | records and arrays |
| Atomic operations | C.6.1 to C.6.5 | `rm_c_6_atomic_operations_plan.md` | `Tests_RM_C_6` | |
| User-defined literals | 4.2.1 | `rm_4_2_1_user_defined_literals_plan.md` | `Tests_RM_4_2_1` | |
| Big numbers | A.5.5 to A.5.7 | `rm_a_5_big_numbers_plan.md` | `Tests_RM_A_5` | |
| Predicates | 3.2.4 | `rm_3_2_4_predicates_plan.md` | see the plan | older than Ada 2022, but found by the survey |
| Container aggregates | 4.3.5 | `rm_4_3_5_container_aggregates_plan.md` | `Tests_RM_4_3_5` | user-defined types and the containers of the library |
| Iterated array components | 4.3.3 | `rm_4_3_3_iterated_components_plan.md` | `Tests_RM_4_3_3` | several choices, `others`, iterators |
| `'Image` and `Put_Image` | 4.10, A.4.12 | `rm_4_10_image_attributes_plan.md` | `Tests_RM_4_10`, `Tests_RM_A_4_12` | also `Ada.Strings.Text_Buffers`, `UTF_Encoding`, `S'Mod` |
| `Nonblocking` | 9.5 | `rm_9_5_nonblocking_plan.md` | `Tests_RM_9_5` | also in the run-time library |
| Conflict checks | 9.10.1 | `rm_9_10_1_conflict_checks_plan.md` | `Tests_RM_9_10_1` | the default policy rejects programs that were accepted before |
| Parallel loops | 5.5, 5.5.1, 5.5.2 | `rm_5_5_parallel_loops_plan.md` | `Tests_RM_5_5` | chunk specifications, chunk parameters, `Parallel_Iterator` |
| Reductions | 4.5.10 | `rm_4_5_10_reductions_plan.md` | `Tests_RM_4_5_10` | arrays, containers, value sequences, also in parallel; a limited accumulator is not reported |
| Reports about aspects | 13.1.1, 13.12.1 | `rm_13_1_1_aspect_reports_plan.md` | `Tests_RM_13_12_1` | unknown aspects, those without effect, wrong entity; restriction `No_Unrecognized_Aspects` |

Two older plans have other names: `procedural_iterators_plan.md` goes with
`Tests_RM_5_5_3`, and `global_aspects_plan.md` with `Tests_RM_6_1_2`.

## 2. Remaining, in order

The order of 1 to 13 is the user's (2026-12-28): five features that are older than Ada 2022 (1 to
6), then seven of Ada 2022. The others follow in the order that was proposed. An aspect that has
no effect gives a warning since 2026-12-28; the table in `semantics/psc-ada_aspects.adb` shows all
of them.

| | Feature | RM | Today | Size |
|---|---|---|---|---|
| 1 | `Type_Invariant` (A) | 7.3.2 | done 2026-12-28, with `Pre'Class` and `Post'Class`; see `rm_7_3_2_type_invariants_plan.md` and `rm_6_1_1_class_wide_contracts_plan.md` | |
| 2 | Finalization of the result in `F (X).C` (B) | 7.6.1 | done 2026-12-28, except for tasks in the result and explicitly aliased parameters; see `rm_7_6_1_finalization_of_prefixes_plan.md` | small |
| 3 | Components of a variant that do not exist (C) | 4.1.3 | done 2026-12-29, for all uses, not only assignments; see `rm_4_1_3_variant_components_plan.md` | |
| 4 | Synchronized interfaces (D) | 9.1, 9.4, 3.9.4 | done 2026-12-29, with controlling access parameters and the rules for overriding; see `rm_3_9_4_synchronized_interfaces_plan.md` | |
| 5 | Quantified expressions over containers (D) | 4.5.8 | error | small |
| 6 | `Ada.Command_Line`, `Ada.Directories`, `Ada.Calendar.Formatting`, the bounded containers (E) | A.15, A.16, 9.6.1, A.18 | missing | large, in parts |
| 7 | `Default_Initial_Condition` | 7.3.3 | not checked, with a warning | small |
| 8 | Containers: the nested package `Stable` | A.18 | missing | medium |
| 9 | Containers: `Tampering_With_Cursors_Prohibited`, and the checks that go with it | A.18 | done 2026-12-29, with a warning for `F (X).Iterate`; see `rm_a_18_2_tampering_and_iterators_plan.md`, section 8 | medium |
| 10 | `Ada.Streams.Storage`, `.Bounded` and `.Unbounded` | 13.13.1 | missing; the survey did not have them | small |
| 11 | Formal types with a default, `type T is private or use Integer` | 12.3, 12.5 | syntax error | medium |
| 12 | `Ada.Containers.Bounded_Indefinite_Holders`, `Ada.Directories.Hierarchical_File_Names` | A.18.32, A.16.1 | missing; the second needs `Ada.Directories` (6) | medium |
| 13 | `Stable_Properties` | 7.3.4 | not checked, with a warning | medium |
| 14 | `Pre` and `Post` of access-to-subprogram types, `Pre` of formal subprograms (those of entries and protected subprograms are done) | 6.1.1 | not checked, with a warning | medium |
| 15 | `No_Return` | 6.5.1 | not checked, with a warning | small |
| 16 | `Small` that differs from the delta | 3.5.10 | wrong values, with a warning | medium |
| 17 | Conditional expressions of a class-wide type whose branches have different specific types | 4.5.7 | error "construct is ambiguous" | small |
| 18 | Renaming of a named number, and of a slice of a variable | 8.5.1 | error; the slice "Not yet supported" | medium |
| 19 | Static expression functions as the bound of a type | 4.9, 6.8 | error; they work in a named number or a case choice | small |
| 20 | `'Enum_Rep`, `'Enum_Val`, `'Nonblocking`, `'Preelaborable_Initialization` | 13.4, 9.5, 10.2.1 | error | small |
| 21 | `C_Variadic_n` | B.3 | convention not known | small |
| 22 | Containers: operations with both a container and a cursor | A.18 | missing | small |

GNAT for comparison: builds use 15.1.2. Newer ones, only for checking tests again, are 16.1.0
(`~/.local/share/alire/toolchains/gnat-aarch64-darwin-16.1.0-1`) and a prerelease of 16.2.0
(`~/.local/share/gnat_extra/gnat_native_16.2.0_832e08ad`). Everything is to move to the latest version later, when the
user says so. What GNAT does wrong is in the `GNAT_Issues_*.md` files of the ACATS_2Y directories.

## 3. Details

* `Object_Size` of a subtype is accepted and gives the value that was specified, but
  has no other effect.
* A nonreturning function works now, also with a body that has `return raise ...`.
* `X.all'Old` in the dependent expression of a postcondition is evaluated on entry
  even if the condition, known on entry, is False, and can raise
  `Constraint_Error`. That is our reading of 6.1.1; GNAT rejects the test program.

## 4. Found on the way, older than Ada 2022

* `Type_Invariant` and `Type_Invariant'Class` are checked since 2026-12-28; see
  `rm_7_3_2_type_invariants_plan.md`. `Static_Predicate` and `Dynamic_Predicate` are checked
  since 2026-12-27; what is still missing is listed in `rm_3_2_4_predicates_plan.md`,
  section 6.
* For a private type or a record type, no error is reported for a range constraint, the
  value of a number declaration, a conversion to or from an integer, or a membership test
  with a range.
* `C + 1` is accepted for a value C of an enumeration type.
* A constant as the actual for an `in out` parameter is reported only if there are
  no other errors, since that check is made when code is generated.
* `'Access` of a protected subprogram.
* C452A01 of the ACATS does not finish.
* Quantified expressions over containers.
* `pragma Import` and the aspect `Import` are rejected as not supported.
* Pragmas that are not known, or that have no effect, are ignored silently.
* `Pre'Class` and `Post'Class` are inherited and checked since 2026-12-28; the few cases that
  are missing are listed in `rm_6_1_1_class_wide_contracts_plan.md`.
* Components that an extension inherits, by their simple name in an invariant or a
  predicate (`T.C` works).
* An `in out` or `out` parameter of a scalar type keeps its new value in the caller if the call
  raises an exception (6.4.1; found 2026-12-28).
* A renaming of, or a loop over, a component that depends on the discriminant of an object that can
  change it is accepted (8.5.1, 5.5.2; found 2026-12-29).
* `O.X'Size` raises no exception if O does not have the component X (4.1.3).
* `subtype S is Integer range F (X)'Range` and `A : Vec (F (X)'Range)` call F twice (3.6.2). See
  `rm_7_6_1_finalization_of_prefixes_plan.md`, section 8.
* `return Item (P.all);`, where P designates an extension of Item and Item is the result type, gives a value that
  is not equal to the original one (3.9, 6.5; CC50A01; found 2026-12-29).
* A constant whose value is the expanded name of another constant, `S : constant String := K.S;`, was an internal
  error or a hang until 2026-12-29. About 40 tests of the ACATS that hung pass since then.
* `R'Digits'Image` and `F'Delta'Image` are syntax errors, since the lexical analyzer takes the second
  apostrophe for the start of a character literal (2.2; found 2026-12-29).
* `Y : access T'Class := X;`, where X is of the type `access T`, overflows the stack of the compiler
  (3.10.2, 4.6; found 2026-12-29).
* A nonabstract type derived from an abstract null extension has to override an inherited function with a
  controlling result, which is not checked (3.9.3 (4); B393005, B393008; found 2026-12-29).
* The body of an entry is not checked for its aspect Global (6.1.2; found 2026-12-29).
* The image of `array (1 .. 2) of T` is `[ 1 => ...,  2 => ...]`, whereas GNAT omits the indexes, since the lower
  bound is that of the index subtype (4.10; found 2026-12-29).
* `package L is new Ada.Containers.Doubly_Linked_Lists (T)` is rejected ("not resolved: L.Next"), since the name of the
  instance hides a local variable L in the body of the generic package (8.3, 12.3; found 2026-12-29).
* `Ada.Containers.Indefinite_Holders` is missing (A.18.18).
* Illegal programs that are accepted (found 2026-12-29 while looking for features of AIs):
  - `case X is` where X is a record or a string (5.4 (4)); for a record with `<>` in a choice the wrong alternative is
    chosen. AI22-0153-1 (generalized case statement) would allow this, but it is not implemented.
  - `X : constant R;` without a completion (7.4 (2)), even though AI22-0168-1 has another syntax for it.
  - A record type with a component of its own type (3.10.1, 3.11.1).
  - A primitive operation of a tagged type T with a parameter of a subtype that does not statically match T (3.9.2 (10)).
* `B.Append (X & "x");`, where B is a vector of strings, is ambiguous, or `Append` is said not to be visible: the
  operators `"&"` of the instance are considered although there is no use clause for it (8.3, 8.4;
  found 2026-12-29).
* A controlled type with an interface as progenitor that is declared directly in a subprogram, not in a
  package, raises an internal `Constraint_Error` (psc-trees-semantics-dynamic.adb:7474; 3.9.4; found 2026-12-29).
* `for C in P.Iterate`, where P is of an access type to a container, is rejected; `P.all.Iterate` works (4.1.3,
  5.5.2; found 2026-12-29).
* `package Lists is new Vectors (Positive, Vector)`, where `Vector` is visible through a use clause for
  another instance of Vectors, is rejected; `Integers.Vector` works (8.4, 12.3; found 2026-12-29).
* Implicit dereference of a whole object or function result, `X := Ref_Obj;` (4.1.5; found
  2026-12-29). It works as a prefix, and for the indexing of containers.
* Objects allocated for a local access type to a library-level type are finalized only at the end
  of the program (7.6.1(11); C761002).
* `T'(F)`, where F is a function, a declare expression or a conditional expression, as the
  initial value of a class-wide object: `Constraint_Error` in the interpreter.
* A call that gets its tag from the context (3.9.2(18)) uses the tag of the declared type.
* `use Big_Integers;`, with the simple name of a sibling, has no effect in the body of a
  child unit. The same is true of a nested package that is named by means of another use
  clause, if both units are in the same file. An inherited subprogram is visible only with a use clause for its unit.
* The actual type of a generic is not compared with the kind of the formal type
  (`range <>`, `mod <>`) nor with its aspect `Atomic`; `aliased` is not required of an
  actual parameter for an `aliased` formal parameter.
* Parameters of an imported function are not checked against their range.
* Signed arithmetic is done in 64 bits: exceeding a smaller base range is not detected.
* For a formal type T, `T'Base'Last` is the same as `T'Last`.
* Named numbers and static expressions of type universal_real are 64-bit floats, not
  exact: with `Tenth : constant := 0.1;`, `Tenth + 0.2 = 0.3` is False.
* Missing units: the bounded containers, `Indefinite_Holders`, the queue containers,
  `Ada.Command_Line`, `Ada.Directories`, `Ada.Wide_Text_IO`, `Ada.Text_IO.Editing`,
  `Ada.Calendar.Arithmetic` and `.Formatting`, `Ada.Locales`, `Ada.Execution_Time`,
  `Ada.Dispatching`, `Ada.Real_Time.Timing_Events`, `Ada.Synchronous_Barriers`,
  `Ada.Task_Termination`, `Ada.Numerics.Generic_Real_Arrays`, `System.Multiprocessors`,
  `System.Storage_Pools.Subpools`.
* A call `P (X)` of a primitive operation of the type of X is accepted without a use clause for the package of P
  (8.4). Found with step 3 of `rm_3_9_4_synchronized_interfaces_plan.md`.
* `testsuite/Ada2Y/tasks/overflow_with_task` fails about once in 40 runs under load, with "erroneous memory access"
  after the second Storage_Error; also before the work on interfaces (measured 2026-12-29 with four builds).
* Functions with a controlling access result, `return access T`, do not dispatch (3.9.2 (4)).

## 5. What worked already at the time of the survey

`@`; `[...]` for arrays, also empty; `for I in` components; `'Reduce` over arrays
and ranges, with filters; filters in loops over arrays and ranges; `parallel` loops
and blocks; procedural iterators; `Global`; renaming without a type; `'Image` of
an object of a scalar type; `'Index` in the contract of an entry; aspects of
parameters; `Discrete_Random.Random` with bounds.
