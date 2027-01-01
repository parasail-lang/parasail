# Missing units of the library: Command_Line, Directories, Calendar, bounded containers

See `ada_2022_gaps.md`. Plan of 2026-12-29, approved by the user the same day;
section 8 has the decisions.
RM: 9.6.1 (`Calendar.Time_Zones`, `.Arithmetic`, `.Formatting`), A.15 (`Command_Line`), A.16
(`Directories`), A.18.19 to A.18.25 (bounded containers).

## 1. What there is, and what the tests need

| Unit | ACATS 4.2 | Today |
|---|---|---|
| `Ada.Command_Line` | CXAF001; BXE2009 mentions it | missing |
| `Ada.Directories` | CXAG001, CXAG003; CXAG002 needs `.Hierarchical_File_Names` | missing |
| `Ada.Calendar.Formatting` | C961001 | missing, with `Time_Zones` and `Arithmetic` |
| 7 bounded containers | CXAI010 to CXAI016, CXAI025 to CXAI031, CXAIB02, 04, 06, 08; BXAI003, 004, 007, 008 | missing |
| Bounded queues | CXAI034, CXAI036 | missing, like the interface `Synchronized_Queue_Interfaces` |
| Unbounded queues, `Indefinite_Holders` | CXAI033, CXAI035; CXAI009 | missing; not part of (E) as such |

`with` of a missing unit is the first error of these tests, so others can show up behind it.

**Objectives without a test in ACATS 4.2** (their names were searched in all of its files): `Time_Zones`;
`Calendar.Arithmetic`, which only the grading tools use; `Day_Of_Week`; `Start_Search`, `Get_Next_Entry` and
`Search`; `Create_Path`; `Modification_Time`; `Directories.Rename`. By its objective C961001 checks only `Image` and
`Value`. The bounded containers are well covered, with one test for each package and more for iterators and references.

## 2. Problems found by trials

1. **The discriminant of a protected type is not visible in its private part**, `Data : Store (1 .. Capacity);`.
   A barrier can use it. Bounded queues need it.
2. **A function result that is converted to an ancestor class is not finalized.** With

       function Up return Reversible_Iterator'Class is (X.Iterate);

   where `X.Iterate` returns `Parallel_Reversible_Iterator'Class`, the vector X stays busy for ever, and its
   finalization raises `Program_Error`. Without the conversion it is right. This concerns programs of the
   user, not only this item.
3. **Streams of containers.** After `Vector'Write` and `Vector'Read` the two vectors share their data, so
   finalization fails: the default attributes treat the pointer as a value. The RM requires that a bounded and an
   unbounded container can read what the other one has written (A.18.19 (12/3 to 15/3)). So all containers
   need stream attributes of their own.

What works: a tagged private type with a discriminant and a controlled component; the check that both have the
same capacity in an assignment; an entry whose barrier uses the discriminant.

## 3. Bounded containers

| | Alternative | For | Against |
|---|---|---|---|
| A | A record with a discriminant around the unbounded container | Little new code for the data | The many operations of each of 7 packages are written again; `Cursor` would be a subtype, so `use` does not make its operators visible |
| B | A script makes the bounded packages from the source of the unbounded ones, as `make_wide_strings.py` does | One source; tampering, iterators and aggregates come with it | The data are still allocated one by one |
| C | New packages with arrays in the record, linked by indexes | Follows the advice "without implicit pointers or dynamic allocation" (A.18.19 (16/3)) | 7 new implementations. Cursors must point to the container, but `Container'Unchecked_Access` of an `in` parameter does not designate the actual object here (C458A01) |

**Recommended: B.** C would gain little here, since the engine has no contiguous composite objects anyway.
What the script changes:

* the discriminants: `Capacity`, and `Modulus` for the hashed ones, with `Default_Modulus`;
* a check where elements are added: `Capacity_Error` if there is no room;
* `Empty (Capacity)`, `Copy`, `Assign`, `Reserve_Capacity`, and the capacity of the results of `To_Vector`,
  `To_Set` and `"&"`;
* the element and key types, which are definite;
* the aspect Pure, without `Global`.

Two rules cannot be followed with B: the advice above, and that the type needs finalization only if its elements
do (A.18.19 (6/3)). A program cannot notice the second one, except by means of restrictions, which are not checked here.

For bounded containers, tampering with elements is the same as tampering with cursors (A.18.19 (17.b/5)).

## 4. Calendar

`Time` holds the *local* time in nanoseconds. So the difference of two times on both sides of a change to daylight
saving time is wrong by an hour: 14400 seconds from 0:00 to 4:00 on 2026-03-08 in New York, where GNAT says
10800. `Image (Date)` with its default `Time_Zone => 0` means UTC, so the offset is needed in any case.

| | Alternative | |
|---|---|---|
| A | Keep local time; ask the host for the offset when a time zone matters | One hour of each year remains ambiguous, and some differences wrong |
| B | `Time` is UTC; `Split` and `Time_Of` ask the host for the offset | Right for arithmetic and `delay until`; `Year (Clock)` costs one more call of the host |

**Recommended: B**, with one new builtin for the offset that belongs to a time. Leap seconds are not counted:
`Difference` returns 0 of them, as with GNAT by default.

## 5. Command_Line

The arguments of an interpreted program have to be told from those of `a2xi`. The user decided that the flags of
`a2xi` go before `-run` or `-command`, and that whatever follows belongs to the program:

    a2xi main.adb -run first second
    a2xi main.adb -command P first second

* After `-run` there is no name of a procedure any more: the main procedure of the last `.adb` file is executed.
  Up to now `-run P` meant the same as `-command P`; that is still so if no `.adb` file is named, as for ParaSail.
* If P has parameters, the words are its parameters, as now. If it has none, as the main subprogram of an Ada
  program, they are only the arguments that `Ada.Command_Line` returns; that was an error.

`Command_Name` is the name of the main procedure. A compiled program has its real arguments and name. The exit
status set by the program is used if it ends normally; an unhandled exception gives 3 as now.

## 6. Directories

One builtin with an operation code and texts as parameters, like `#host_environment`, calls `Ada.Directories` of
GNAT; so the operations are those of GNAT for each system. Errors come back as a code for `Name_Error`,
`Use_Error`, `Status_Error` or `Device_Error`, with a message. A search reads all entries when it starts, and
`Search_Type` keeps them, so no handle of the host stays open. The functions on names (`Simple_Name`, `Compose`
and so on) also use the host.

`Set_Directory` changes the directory of the whole interpreter. All sources should have been read by then, which
step 4 has to check.

`Ada.Directories.Hierarchical_File_Names` is mostly computation on names, and CXAG002 needs
it. **Recommended:** include it here. `Ada.Directories.Information` is optional and not planned.

## 7. Steps, with a commit after each

| | Step | Tests |
|---|---|---|
| 0 | Objectives and new tests in ACATS_2Y, for the objectives of section 1 that have none: `Tests_RM_9_6_1`, `Tests_RM_A_16` | checked with GNAT |
| 1 | The front end: problems 1 and 2 of section 2 | Ada2Y |
| 2 | Calendar: UTC, `Time_Zones`, `Arithmetic`, `Formatting` | C961001, the other C96 tests, new ones |
| 3 | `Command_Line`, and arguments after `-run` and `-command P` | CXAF001 |
| 4 | `Directories`, `Hierarchical_File_Names` | CXAG001 to CXAG003, new ones |
| 5 | The script; `Bounded_Vectors`, `Bounded_Doubly_Linked_Lists` | the CXAI, CXAIB and BXAI tests for them |
| 6 | Bounded hashed and ordered maps and sets, multiway trees | the rest of them |
| 7 | Streams of all containers (problem 3) | Ada2Y |
| 8 | Queues: the interface, two bounded and two unbounded ones; `Indefinite_Holders` | CXAI009, 033 to 036 |
| 9 | Checks at the end: full ACATS, the six suites, compiled code, notes | |

Each unit also gets `Global` and `Nonblocking` as in the RM. After each step: Ada2Y, all tests of
ACATS_2Y, and a random sample of the ACATS. 28 more C tests of the ACATS can pass, unless they show other errors.

## 8. Decisions of the user (2026-12-29)

1. **Bounded containers** are made by a script from the unbounded ones (B).
2. **Time** is UTC (B).
3. **Arguments**: no `--`. The flags of the compiler go before `-run` or `-command`, those of the program after it; see
   section 5.
4. **Extra units**: the queues, `Indefinite_Holders` and `Hierarchical_File_Names` are included.
   `Bounded_Indefinite_Holders` has a plan of its own, `rm_a_18_32_bounded_indefinite_holders_plan.md`.
5. **Streams of containers** are corrected (step 7).

## 9. Progress and findings

| Step | Commit | Remarks |
|---|---|---|
| 0 Tests | 448dffc in ACATS_2Y | C961002 to C961004, CXAG004 to CXAG006. GNAT 16.2.0 fails C961002, CXAG004 and CXAG006, see `GNAT_Issues_*.md` there; it does not have the new functions of C961004 |
| 1 The front end | c062869 | `tasks/bounded_buffer.adb`, `tagged/convert_result.adb` in Ada2Y |
| 2 Calendar | c78d110 | `calendar/local_times.adb`, `calendar/differences.adb`; C961001 to C961004 pass |
| 3 Command_Line | f470017 | `command_line` in Ada2Y; CXAF001 passes |
| 4 Directories | d3470a0 | `directories` in Ada2Y; CXAG001 to CXAG007 pass |
| 5 Script, bounded vectors and lists | ad49ec3 | `bounded_containers` and `subprograms/implicit_dereference.adb` in Ada2Y; CXAI001, 002, 010, 011, 017 to 021, 024 to 026, CXAIA02 and CXAIB02 pass |
| 6 Bounded maps, sets and trees | 92aec94 | `bounded_containers`, `container_errors`, `containers/nested_elements.adb`, `packages/nested_use.adb` and `private_types/deferred_in_function.adb` in Ada2Y; 58 of the 70 ACATS tests of containers pass |
| 7 Streams | e308a04 | `streams/container_streams.adb`, `streams/bounded_input.adb` and `packages/hiding_object.adb` in Ada2Y |
| 8 Queues and holders | c8dfbac | `containers/queues.adb`, `containers/holders.adb` and `containers/deref_call.adb` in Ada2Y; CXAI009 and CXAI033 to CXAI036 pass. Of the 70 ACATS tests of containers, 64 pass |
| 9 Checks | this one | Full ACATS at c8dfbac: 2295 pass, none lost and 71 gained since 314fd29; the lists `expected_pass_42*.txt` have 69 more. The six suites show only the known failures, and Ada2Y passes also with shared generics. Compiled code gives the same as the interpreter for 307 programs; 100 are skipped and 2 differ, both as expected (`user_defined_literal_errors/aspects`; `command_line/show_arguments`, since `Command_Name` is the executable). All files agree on the type descriptors |

**Step 1.**

* The parser keeps the constraint of a component of a protected type if it depends on a discriminant, and
  `Declare_Concurrent` treats it like that of a record component. `T.Capacity`, with the name of the type
  as the prefix, is still not accepted in the private part.
* A class-wide result that is converted to the class of an interface other than the first progenitor needs
  another view, so the object was copied. Both copies were finalized, but the limited value was not adjusted:
  the count of the iterators became negative. `Emit_Type_Conversion` now moves the value: the operand
  is registered as a part until the new object has it, and is then released.
* Errors that are not reported: a discriminant that is not alone in a constraint, `Capacity .. 2 * Capacity`
  (3.8 (12/3)), and a limited component in an extension of a type that is not limited (3.9.1).

**Step 2.**

* `T'Base'First` and `T'Base'Last` of a fixed point type were those of a universal integer, although the
  arithmetic has 64 bits, so `Duration'Last` could not be added to anything. They are now 2^63 - 1 units
  (`A2X.Core.Fixeds`). C96005D found this.
* `Duration'Image` now has nine decimals (3.5.10); before, it had the form of a `Univ_Real`. The digits
  after the fifteenth or so are not exact, since `ada_image` goes through floating point. The same
  is true for a conversion of a large `Duration` to `Integer`; `Ada.Calendar` and `Ada.Real_Time` use an
  unchecked conversion instead.
* An ambiguous call is not always reported: after `use Ada.Calendar, Ada.Calendar.Formatting`, a call
  `Time_Of (Y, M, D, S)` is ambiguous (8.6), because of the parameters with defaults, but one is taken.
* GNAT 16.2.0 is wrong for differences of centuries; see issue 3 in `GNAT_Issues_RM_9_6_1_Calendar_Formatting.md`.

**Step 3.**

* The interpreter gives the words after `-run` or `-command` to `PSC.Interpreter.Host_IO`, both before the library
  packages are elaborated and when a command is executed. Compiled code does not do that, so there the
  arguments are those of the host.
* In compiled code, an argument that is used in the elaboration of a library package is not seen, since that is
  done by the compiler. This is an old limitation, which also concerns `Clock` and environment variables.

**Step 4.**

* All operations go through `#host_directory_text`, whose first parameter says which; the error message of the
  host is that of the exception. `Host_IO.Check` now takes such a message.
* A search reads the kind, size, time and names of all entries when it starts, so an entry keeps those values if
  the file changes (note 2 in A.16). The size of an entry that is not an ordinary file is 0.
* Two errors of GNAT are avoided: a null string as a base name (issue 2 in `GNAT_Issues_RM_A_16_Directories.md`), and
  the missing dot in `Hierarchical_File_Names.Compose` (issue 3). Issue 1 does not concern us, since
  `Start_Search` ends the earlier search first.
* `Set_Directory` is no problem for the interpreter: all sources have been read when the program starts.

**Step 5.**

* `build/make_bounded_containers.py` makes the bounded units. Each change is a text that must occur exactly once in
  the unbounded unit, so a change of that unit cannot be missed silently. Run the script after each such change.
* Two rules are not followed, since the elements are allocated one by one as in the unbounded containers: the
  advice to avoid allocators (A.18.19 (16/3)), and that a bounded container needs finalization only if its
  elements do (A.18.19 (6/3)).
* `Assign` and `Move` of a bounded container cannot use an assignment of the whole object, since the
  capacities, which are discriminants, can differ.
* The ACATS tests of the containers use a reference as an element, `X := V.Reference (I);`. The implicit
  dereference of a whole object or function result (4.1.5) was missing, and is now an interpretation
  of the name beside the direct one, which is preferred. `case R is`, with no expected type, is not handled.
* `Insert` with default elements was missing in the unbounded vectors and lists.

**Step 6.**

* A script compared our specifications with the text of the RM. All operations of Ada 2022 that were
  missing in the unbounded containers were added: those with a container and a cursor, `Maximum_Length`,
  `Insert` with default elements, `Generic_Keys` with `Update_Element_Preserving_Key` and
  `Reference_Preserving_Key`, `Copy_Local_Subtree`, `Meaningful_For`, `Is_Ancestor_Of`, `Empty` and others.
  `Slice` and `Replace_Slice` are left out, because they belong to the next revision (A.18.2, `/6`).
* `Capacity_Error` is raised only if an element is really added: `Include` for an existing key is fine for a
  full map (CXAI012). All insertions in maps and sets go through `Add_Node`.
* The discriminant `Modulus` of the hashed containers is stored, but the size of the hash table does not depend on it.
* The cursor of an element of a set still denotes it after `Replace_Element` (`Replace_Key` in `Hash_Tables` and
  `Ordered_Trees` moves the node).
* The root node of a tree belongs to the object, so that a cursor to the root is still valid after an
  assignment. An assignment finalizes the target first, but a moved function result gets no `Adjust`, so
  `Finalize` leaves the address of the object in its old root (`Home`).
* RM contradiction: A.18.8 (50/5) and A.18.9 (62/5) give the nested generic package `Generic_Keys` the aspect `Global`, which 6.1.2 (10/5)
  allows only for library packages, among packages. The aspect is left out in our units.
* `Constant_Reference_Type.Element` is now of an access-to-constant type, so a change of an element of
  a set or of a constant container is an error. That needed `Is_Variable` to tell the two kinds of
  references apart, so that `for E of C` uses `Variable_Indexing` just for a variable (5.5.2 (8/3)). An `in out`
  actual is checked by the code generator, which does not run if there are other errors. BXAI005 to BXAI008,
  BXAIA03 and BXAIA04 miss one error each for this reason. The operands of the resolved call would have to be
  checked in the static phase; those of the original call have not been resolved.
* An expression function of a visible part that uses a deferred constant is split into a declaration and a
  completion after the full declarations (`Split_Function` in `ada_strict.y`).
* `use P; use Q;`, where `Q` is declared in `P`, now works, but not yet if `P` is another library unit of the same
  file (CXAI008).
* A call `Maps.Key (C)` was taken for a type conversion if a type `Key` was directly visible.

**Step 7.**

* Each container has `Read` and `Write` of its own: the number of elements (`Count_Type`) and then each element,
  or its key and the element, with `'Output`, since the types can be indefinite. A tree has the number of its nodes,
  and then for each node the number of its children and the children.
* A bounded container writes the same, so `'Read` works between the two kinds. Its `'Output` has no
  discriminants either; `'Input` makes an object whose capacity is the number of elements (and the default `Modulus`).
  `'Read` raises `Capacity_Error` if the elements don't fit.
* `'Read` and `'Write` of a cursor raise `Program_Error`.
* GNAT 15.1.2 and 16.2.0 raise `Capacity_Error` when a set that was written with `Hashed_Sets.Set'Output` is
  read with `Bounded_Hashed_Sets.Set'Input`, in `streams/bounded_input.adb`.
* An object hides the enclosing unit of the same name: in the instance L of a generic package, `L.Next` is a
  component of a local variable L (8.3).

**Step 8.**

* The queues are protected types that implement the interface; nothing was needed in the front end. The body of
  an unbounded queue has a linked list as its component, which is finalized with it. A bounded queue has an array.
  A bounded priority queue is a sorted array with the head at its end, so `Enqueue` moves elements but `Dequeue` does not.
* RM contradiction: A.18.28 (6/5), and the same in the other three packages, gives the protected functions
  `Current_Use` and `Peak_Use` the aspect `Nonblocking`, which 9.5 (21/5) does not allow for protected operations.
  The aspect is left out in our units.
* `Max_Capacity` (A.18.29 (2/6)) belongs to the next revision and is left out.
* `Empty_Holder` is a function, as the other empty containers are. There are no pre- and postconditions as in the RM; the
  bodies make the checks.
* A reference that is the result of a function without parameters is now dereferenced in a prefix: `H.Reference.Size`,
  `H.Reference.Area`, `H.Reference (2)` and `H.Reference := X`, and so is an object of a reference type,
  `R.Size` (4.1.5). GNAT 15.1.2 and 16.2.0 reject `H.Reference (2)` ("too many arguments in call"), although they
  accept the slice `H.Reference (2 .. 3)`; `containers/deref_call.adb` has that, and is the only new
  test that GNAT does not compile.
