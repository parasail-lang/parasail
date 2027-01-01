# Ada 2022 features in strict Ada: what is done, and what remains

The survey of 2026-12-27, at 22c91f0, was made with 164 small programs, one for
each feature, run with `a2xi`, and with GNAT 15.1.2 where GNAT knows the
feature. It does not cover every rule of the RM. The gaps in sections 2 and 3 were
tried again on 2026-12-28, at 594ea74, and the note was rearranged then. On 2026-12-29, at 314fd29,
section 1 was completed, and most of the gaps in sections 2 and 4 were tried once more.

`stt/work` at e26c087 was merged into `stt/ada2022` on 2026-12-29. This brought the privacy of private
types (their components, literals and predefined operators are not visible outside the package), the
reports about premature uses of private types and deferred constants, and renamings of predefined
operators such as `Ada.Calendar.">"`. An image shows the components of a private type nevertheless:
the trees that the front end makes for it have `Sees_Full_View`.

Everything in section 1 is on the branch `stt/ada2022`. Compiled code (`a2xc.csh`) gives the same
results as the interpreter for the programs in `testsuite/Ada2Y`; section 6 has the latest figures.

## 1. Done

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
| Procedural iterators | 5.5.3 | `procedural_iterators_plan.md` | `Tests_RM_5_5_3` | also `Allows_Exit`, `Parallel_Iterator` |
| `Global`, `Global'Class` | 6.1.2, H.7 | `global_aspects_plan.md` | `Tests_RM_6_1_2` | also in the run-time library |
| Quantified expressions over containers | 4.5.8 | `rm_4_5_8_quantified_expressions_plan.md` | `Tests_RM_4_5_8` | also iterators, matrices, function results, types derived from Boolean, rules about parentheses; `Overlaps_Storage` and `Has_Same_Storage` (13.3) |
| Tampering checks of containers | A.18 | `rm_a_18_2_tampering_and_iterators_plan.md` | `Ada2Y` | `Tampering_With_Cursors_Prohibited` and so on; a warning for `for C in F (X).Iterate` |
| Uses of features that are not yet standard | | `ada_issue_status_plan.md` | `Ada2Y/issue_status` | levels Proto, ARG, Ada2Y, Ada22; flags `-allow-status`, `-require-status`, `-all-ai-uses` |
| Formal types with a default, `type T is private or use Integer` | 12.3, 12.5 | `rm_12_5_formal_type_defaults_plan.md` | `Tests_RM_12_5` | and all actual types are compared with the formal types, 12.5.1 to 12.5.5 |

Features that are older than Ada 2022, which the survey found missing:

| Feature | RM | Plan | Tests | Notes |
|---|---|---|---|---|
| Type invariants | 7.3.2 | `rm_7_3_2_type_invariants_plan.md` | `Tests_RM_7_3_2` | with `Type_Invariant'Class` |
| `Pre'Class` and `Post'Class` | 6.1.1 | `rm_6_1_1_class_wide_contracts_plan.md` | ACATS 4.2 | inherited, with the legality rules |
| Finalization of the result in `F (X).C` | 7.6.1 | `rm_7_6_1_finalization_of_prefixes_plan.md` | `Tests_RM_7_6_1` | except for tasks in the result (step 6) and explicitly aliased parameters (step 7), which await a decision |
| Components of a variant that do not exist | 4.1.3 | `rm_4_1_3_variant_components_plan.md` | `Tests_RM_4_1_3` | for all uses, not only assignments |
| Library units: `Ada.Command_Line`, `Ada.Directories`, `Ada.Calendar` with its children, bounded containers, queues, holders | A.15, A.16, 9.6.1, A.18 | `rm_a_15_missing_library_units_plan.md` | `Tests_RM_A_16`, `Tests_RM_9_6_1`, ACATS 4.2 | also `Hierarchical_File_Names` and streams of containers; arguments of the program follow `-run` or `-command P` |
| Default initial conditions | 7.3.3 | `rm_7_3_3_default_initial_conditions_plan.md` | `Tests_RM_7_3_3` | also of formal types; left out in the run-time library, where they can never be False |
| Synchronized, task and protected interfaces | 3.9.4, 9.1, 9.4 | `rm_3_9_4_synchronized_interfaces_plan.md` | `Tests_RM_3_9_4` | with select, requeue and controlling access parameters |
| Stable views of containers, `Iterator_View` | A.18, 5.5.1, 5.5.2 | `rm_a_18_stable_containers_plan.md` | `Tests_RM_A_18`, `Tests_RM_5_5_2` | the indefinite containers have some operations in `Stable` that the RM omits |
| Holders with a bound, `Ada.Containers.Bounded_Indefinite_Holders` | A.18.32 | `rm_a_18_32_bounded_indefinite_holders_plan.md` | `Tests_RM_A_18_32` | with correct sizes of records and class-wide objects (13.3), and a check of all type conversions (4.6) |
| Stable properties, `Stable_Properties`, `Stable_Properties'Class` | 7.3.4 | `rm_7_3_4_stable_properties_plan.md` | `Tests_RM_7_3_4` | also of inherited subprograms and in renamings; a warning for endless recursion; left out in the run-time library |
| Contracts of access-to-subprogram types and formal subprograms: `Pre`, `Post` | 6.1.1 | `rm_6_1_1_access_and_formal_contracts_plan.md` | `Tests_RM_6_1_1` | with `'Access` of protected subprograms; a warning for derived types, which do not inherit them |
| The scope of use clauses | 8.4 | `rm_8_4_use_clause_scope_plan.md` | `Tests_RM_8_4` | not for operators and primitive operations, which are visible without one |
| The small of fixed point types: `Small`, and a power of two as the default | 3.5.9, 3.5.10 | `rm_3_5_10_small_plan.md` | `Tests_RM_3_5_10` | not for derived types, with a warning |
| Nonreturning subprograms: `No_Return` | 6.5.1 | `rm_6_5_1_no_return_plan.md` | `Tests_RM_6_5_1` | with AI22-0090-1 for formal subprograms and AI22-0093-1; not for access-to-subprogram types |
| Conditional expressions of a class-wide type with branches of different types; class-wide expressions where a specific type is expected | 4.5.7, 3.9.2 | `rm_4_5_7_conditional_tagged_plan.md` | `Tests_RM_4_5_7` | the plan lists illegal uses that are accepted |
| Static expression functions in the definitions of types; rules for the aspect `Static` and for named numbers | 6.8, 4.9, 3.3.2 | `rm_6_8_static_functions_plan.md` | `Tests_RM_6_8` | the plan lists illegal uses that are accepted |
| `'Enum_Rep`, `'Enum_Val`, and the rules for enumeration representation clauses | 13.4 | `rm_13_4_enum_codes_plan.md` | `Tests_RM_13_4` | objects still hold position numbers, also for `Unchecked_Conversion` |
| The attribute `'Nonblocking` | 9.5 | `rm_13_4_enum_codes_plan.md` | `Tests_RM_9_5` (C950050) | GNAT 16 does not have it |
| Renaming of a slice of a variable, and of a named number without a type | 8.5.1 | `rm_8_5_1_slice_renaming_plan.md` | `Tests_RM_8_5_1` | not `S renames V (T)` with a subtype T; also as the actual for a formal `in out` object |
| The conventions `C_Variadic_n` | B.3 | `rm_B_3_c_variadic_plan.md` | `Tests_RM_B_3` | only the rules, since `Import` is not supported |
| Streams in memory: `Ada.Streams.Storage`, `.Bounded`, `.Unbounded` | 13.13.1 | `rm_13_13_1_memory_streams_plan.md` | `Tests_RM_13_13_1` | with all contracts of the RM; a bounded one has at most 65533 elements in the interpreter |
| Preelaborated and pure units, `Preelaborable_Initialization` and its attribute | 10.2.1 | `rm_10_2_1_preelaboration_plan.md` | `Tests_RM_10_2_1` | the plan lists the rules that are not checked, among them some of AI22-0051-2 |

Plans without a subclause in their name were written before that naming was agreed, or do not concern
one subclause.

## 2. Remaining, in order

The order of 1 to 13 is the user's (2026-12-28). Items 1 to 13 are done and have moved to section 1;
the others keep their numbers, since other notes refer to them. Items 14 to 23 are done as well. The order since 2026-12-31: the
range check when a function call copies a parameter back (done), the errors with access-to-subprogram types (in section 4;
objectives, tests and `rm_3_10_access_to_subprogram_plan.md` are ready, and the plan awaits the user's review), 16 (done), the small
items 15, 17, 19, 20 and 21 (done), 18 and 22 (done). An aspect that has
no effect gives a warning since 2026-12-28; the table in `semantics/psc-ada_aspects.adb` shows all
of them.

Nothing on this list is left but the errors with access-to-subprogram types.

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

* For a private type or a record type, no error is reported for the value of a number
  declaration. (A range constraint, a membership test with a range and a conversion are errors now.)
* `C + 1` is accepted for a value C of an enumeration type.
* A constant as the actual for an `in out` parameter is reported only if there are
  no other errors, since that check is made when code is generated.
* `'Access` of a protected subprogram works only for an object at library level or in the same subprogram, a component of one, or
  one that is designated by a constant (3.10.2 (32); C3A0018, C3A0027, C3A0029; 2026-12-31).
* A slice, or a conversion that changes the representation, as in `F (Integer (Fl))`, cannot be the actual for an `in out` or `out` parameter if the call is part of an
  expression: error "Must be a variable" (6.4.1; found 2026-12-31). It works if the call is a statement.
* In a body that instances share (`-share`), a parameter of a formal type is passed by reference, even if the actual type is elementary (6.2 (3)).
* `P.all` for an access-to-subprogram value P cannot be the actual for a formal subprogram, and `=` of a formal private type is not found if the actual type is an
  access-to-subprogram type (found 2026-12-31). Also, `(if C then F'Access else null)` is not accepted for such a type.
* Access-to-subprogram types with the same profile are not told apart: a value of one is accepted where another is expected, overloading on them is a
  conflict, and the name of an unprotected subprogram is accepted for an access-to-protected type (3.10.2 (32); found 2026-12-31).
* `=` and `/=` of two access-to-subprogram values are not supported, only a comparison with `null` (4.5.2; found 2026-12-31).
* The null exclusion of an access-to-subprogram subtype is checked only for parameters, not in assignments, conversions and
  qualified expressions (3.10; found 2026-12-31).
* `'Access` of a formal subprogram, and a renaming-as-body of one, are not rejected (6.3.1 (17/3); found 2026-12-31).
* `T'Class (X) := E` for a variable X of type T raises no `Constraint_Error` if the tag of E is not that of T. X gets the components that it
  has in common with E (5.2 (10); found 2026-12-31). The check is made for other class-wide targets.
* `'Access` of a library subprogram Q that is not in a package gives an internal error, if Q has parameters and a separate declaration. If it
  has only a body, then a call of Q from another unit is rejected ("not resolved"); it works without parameters (10.1.4; found 2026-12-31).
* `(if B then P'Access else Q'Access)` for subprograms P and Q is rejected ("does not resolve", 4.5.7; found 2026-12-31).
* C452A01 of the ACATS fails: equality of some types of the library, such as `Exception_Id`, does not compose.
* CXC7004 (task attributes) is no longer rejected, but does not finish (found 2026-12-29).
* `Overlaps_Storage` and `Has_Same_Storage` do not recognize an object and a part of it.
* `pragma Import` and the aspect `Import` are rejected as not supported.
* Pragmas that are not known, or that have no effect, are ignored silently.
* Components that an extension inherits, by their simple name in an invariant or a
  predicate (`T.C` works).
* A renaming of, or a loop over, a component that depends on the discriminant of an object that can
  change it is accepted (8.5.1, 5.5.2; found 2026-12-29).
* `O.X'Size` raises no exception if O does not have the component X (4.1.3).
* `subtype S is Integer range F (X)'Range` and `A : Vec (F (X)'Range)` call F twice (3.6.2). See
  `rm_7_6_1_finalization_of_prefixes_plan.md`, section 8.
* `return Item (P.all);`, where P designates an extension of Item and Item is the result type, gives a value that
  is not equal to the original one (3.9, 6.5; CC50A01; found 2026-12-29).
* `R'Digits'Image` and `F'Delta'Image` are syntax errors, since the lexical analyzer takes the second
  apostrophe for the start of a character literal (2.2; found 2026-12-29).
* `Y : access T'Class := X;`, where X is of the type `access T`, overflows the stack of the compiler
  (3.10.2, 4.6; found 2026-12-29).
* A nonabstract type derived from an abstract null extension has to override an inherited function with a
  controlling result, which is not checked (3.9.3 (4); B393005, B393008; found 2026-12-29).
* The body of an entry is not checked for its aspect Global (6.1.2; found 2026-12-29).
* The image of `array (1 .. 2) of T` is `[ 1 => ...,  2 => ...]`, whereas GNAT omits the indexes, since the lower
  bound is that of the index subtype (4.10; found 2026-12-29).
* The predefined operators of a numeric type of another package, `X.C + 5`, are accepted without a use clause (8.4 (11); found 2026-12-31).
* `Stable_Properties` of a type that is derived directly in the declarative part of a subprogram or block, not in a package, is not checked
  for the inherited subprograms (7.3.4 (29.c/5); found 2026-12-31).
* `Stable_Properties` of a task type or protected type only gives a warning (7.3.4; found 2026-12-31).
* A nondispatching call of an operation of an abstract type, which is not abstract, is not rejected if its `Pre'Class` or `Post'Class` calls an
  abstract function; the call dispatches (6.1.1 (18.2/5); found 2026-12-31).
* Illegal programs that are accepted (found 2026-12-29 while looking for features of AIs):
  - `case X is` where X is a record or a string (5.4 (4)); for a record with `<>` in a choice the wrong alternative is
    chosen. AI22-0153-1 (generalized case statement) would allow this, but it is not implemented.
  - `X : constant R;` without a completion (7.4 (2)), even though AI22-0168-1 has another syntax for it.
  - A record type with a component of its own type (3.10.1, 3.11.1). This gives "stack overflow" as an internal
    error, not a message about the type.
  - The initialization of a limited object by another one if that is in parentheses, qualified or converted, in an
    allocator, or in an aggregate (7.5 (2.1/3); B750A01 to B750A07). `Y : T := X;` and `return X;` are reported since
    2026-12-30, like assignment and `"="` for all limited types.
  - `D : A (0 .. N - 1);` where N is a discriminant (3.8 (12); B38003A, B38003B; found 2026-12-30).
  - A primitive operation of a tagged type T with a parameter of a subtype that does not statically match T (3.9.2 (10)).
* `B.Append (X & "x");`, where B is a vector of strings, is ambiguous, or `Append` is said not to be visible: the
  operators `"&"` of the instance are considered although there is no use clause for it (8.3, 8.4;
  found 2026-12-29).
* `Child (F).N`, where F is a function without parameters with the result `Root'Class`, is rejected ("Cannot resolve
  operand of type conversion"); `Child (F (1)).N` works (4.6; found 2026-12-30).
* An operation that is inherited from a parent that allows blocking and from a nonblocking interface, and is null
  or abstract, is said to block (9.5 (29/5); found 2026-12-30).
* An array with more than 65533 components raises `Constraint_Error`, also in `Append` of a vector
  (3.6; found 2026-12-30).
* A controlled type with an interface as progenitor that is declared directly in a subprogram, not in a
  package, raised an internal `Constraint_Error` (3.9.4). A simple case works at 314fd29.
* `for C in P.Iterate`, where P is of an access type to a container, is rejected; `P.all.Iterate` works (4.1.3,
  5.5.2; found 2026-12-29).
* `package Lists is new Vectors (Positive, Vector)`, where `Vector` is visible through a use clause for
  another instance of Vectors, is rejected; `Integers.Vector` works (8.4, 12.3; found 2026-12-29).
* In the private part of a protected type T, a discriminant cannot be named `T.Capacity` (9.4; `Capacity` works
  since c062869).
* An object from an allocator of a local access type to an interface class, `new Moved'Class'(F)`, that is initialized
  with a class-wide function result is not finalized with its collection (7.6.1; found 2026-12-29).
* Implicit dereference of a whole object without an expected type, `case Ref_Obj is` (4.1.5).
* Objects allocated for a local access type to a library-level type are finalized only at the end
  of the program (7.6.1(11); C761002).
* `T'(F)`, where F is a function, a declare expression or a conditional expression, as the
  initial value of a class-wide object: `Constraint_Error` in the interpreter.
* A call that gets its tag from the context (3.9.2(18)) uses the tag of the declared type.
* `use Big_Integers;`, with the simple name of a sibling, has no effect in the body of a
  child unit. An inherited subprogram is visible only with a use clause for its unit.
* The actual type of a generic is compared with the formal type (12.5.1 to 12.5.5), but not its aspect `Atomic`, nor an
  actual package with the actual part of a formal package; see section 6 of `rm_12_5_formal_type_defaults_plan.md`.
  `aliased` is not required of an actual parameter for an `aliased` formal parameter.
* Parameters of an imported function are not checked against their range.
* Signed arithmetic is done in 64 bits: exceeding a smaller base range is not detected.
* For a formal type T, `T'Base'Last` is the same as `T'Last`.
* Named numbers and static expressions of type universal_real are 64-bit floats, not
  exact: with `Tenth : constant := 0.1;`, `Tenth + 0.2 = 0.3` is False.
* `C (I)`, for a constant container or a set `C`, as an actual for an `in out` parameter is reported only
  if the unit has no other errors (BXAI005 to BXAI008, BXAIA03, BXAIA04).
* `use Q;`, where `Q` is declared in a package `P` that is another library unit of the same file, after `use P;`
  (CXAI008).
* Missing units:
  `Ada.Wide_Text_IO`, `Ada.Text_IO.Editing`, `Ada.Locales`, `Ada.Execution_Time`,
  `Ada.Dispatching`, `Ada.Real_Time.Timing_Events`, `Ada.Synchronous_Barriers`,
  `Ada.Task_Termination`, `Ada.Numerics.Generic_Real_Arrays`, `System.Multiprocessors`,
  `System.Storage_Pools.Subpools`.
* A call `P (X)` of a primitive operation of the type of X is accepted without a use clause for the package of P
  (8.4). Found with step 3 of `rm_3_9_4_synchronized_interfaces_plan.md`.
* `testsuite/Ada2Y/tasks/overflow_with_task` fails about once in 40 runs under load, with "erroneous memory access"
  after the second Storage_Error; also before the work on interfaces (measured 2026-12-29 with four builds).
* `function F ... renames G (<>);`, which is illegal, gives an internal error, though the program is rejected (BC31004 of
  ACATS_2Y; found 2026-12-30).
* A volatile or atomic object of a composite type that is not a by-reference type must be passed by copy if the formal parameter is neither (C.6). CXC6002
  passed by accident until an assignment kept the object (dae3bf9). `Volatile` of an object is not recorded yet (found 2026-12-31).
* `Exception_Name (Null_Id)` returns a name; it must raise `Constraint_Error` (11.4.1 (14); found 2026-12-31).
* A generic child of an instance, `package I is new Inst.Child;`, is not found (10.1.1 (20), 12.3; found 2026-12-31).
* A call `P;` is not ambiguous if there are two use-visible procedures, `P` and `P (Z : Integer := 3)`, nor if two renamings of one subprogram
  are use-visible (8.6, 8.4; BA2013A and B84006A; found 2026-12-31).
* In a positional aggregate of an extension with new discriminants, the inherited components come first, though the discriminants
  should: for `type Text (N : Natural) is new Root with ...`, `(1, 2, 3)` gives N the value 2 without an error (3.9.1, 4.3.1; found 2026-12-31).
* Conversions between array types: a difference in constraints of the component subtypes, or in aliased components, is not
  reported (4.6 (24.5, 24.6)).
* The default `is <>` for `"="` is found for a type of another package without a use clause (12.6 (10); found 2026-12-31).
* `T'Size` counts one word for a component of the type T whose bounds depend on a discriminant, so it can be less than the size of an
  object (13.3).
* Functions with a controlling access result, `return access T`, do not dispatch (3.9.2 (4)).
* A package with the same name as a type that it declares: `type W is new M.M with null record;` is rejected with "Type of
  object not defined", as is `new M.N` for another type of M. This does not depend on instances or aspects (found
  2026-12-29 with 7.3.3).
* A function with a parameter of a tagged type T and a result of a private type is not inherited by an extension of T that is
  declared in the same visible part, before the full declaration of the private type (3.4, 7.3.1). An extension in
  another package inherits it (found 2026-12-29 with A.18).
* `X'Access` and `X'Unchecked_Access` are accepted if X is not aliased (3.10.2 (24, 25); found 2026-12-29).
* `List (C) := 1;`, where C is a cursor of `Stable`, gives the message `"Reference" is not visible` without a position, besides
  the right one (found 2026-12-29).
* Within the visible part of a package, the components of a private type are visible before its full declaration, for
  example in an expression function or in `Type_Invariant => T.Count = 0`. `Default_Initial_Condition` and
  `Type_Invariant'Class` have a check of their own.

## 5. What worked already at the time of the survey

`@`; `[...]` for arrays, also empty; `for I in` components; `'Reduce` over arrays
and ranges, with filters; filters in loops over arrays and ranges; `parallel` loops
and blocks; procedural iterators; `Global`; renaming without a type; `'Image` of
an object of a scalar type; `'Index` in the contract of an entry; aspects of
parameters; `Discrete_Random.Random` with bounds.

## 6. Results on 2026-12-31 (after item 23, the scope of use clauses)

| Check | Result |
|---|---|
| Ada2Y | all 103 topics pass |
| ACATS 4.2 | 2407 tests on the lists `expected_pass_42*.txt`, 14 more than after item 14. New with the parameters by copy: C393A02, C393A06, C620001, C620002, C62003B, C95072B, CC30004; with the use clauses: B84002B, B84004A, B84007A, B84008B, C87B48A, CA2002A. C954015 and CB1010A passed in the last four runs. CXC6002 is no longer on the list (section 4). Seven tests that depend on timing only passed when run again |
| ACATS_2Y | 147 tests pass, and most of the others need features of Ada 202Y that are not implemented |
| The other languages | only the known failures: ParaSail 10, Ada202x 23, Sparkel 3, Javallel 0, Parython 1 (`parse_tree`), and `core_clock`, which depends on timing |
| Compiled code | 377 programs give the same as with the interpreter, 130 are skipped (most have deliberate errors), 3 differ as expected: `user_defined_literal_errors/aspects`; `command_line/show_arguments`, since `Command_Name` is the executable; and `tasks/overflow_with_task`. All 320 type descriptors agree between files |

All of them ran with the code of cb3d832.
