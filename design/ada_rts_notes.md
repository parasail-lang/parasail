# Notes: Ada run-time library and ACATS work

What was learned while carrying out `ada_rts_plan.md`. Newest facts replace
older ones; numbers have dates.

## Where things stand (2026-12-26)

Phases 0 to 6 are done, streams included. The run-time units that are still
missing are listed in "Run-time library added in phase 6".

### Parsing: files with no syntax error

"Pending" files parse in full, but use something reported as "Not yet
supported: ...".

| Suite | Files | Dialect, as is | Dialect, lowercased | Strict: clean | Pending | Syntax error | Timeout |
|-------|-------|------|------|------|------|------|------|
| 2.6 | 2458 | 22 | 198 | 886 | 1570 | 0 | 2 |
| 4.2 | 2755 | 29 | 203 | 1009 | 1742 | 2 | 2 |

* The 2.6 total is 4 more than in the plan because class D is included.
* The timeouts (C43106A, C87B07D) are not in the parser; see "Bugs".
* The two syntax errors, C250001 and C250002, are UTF-8 files with non-ASCII
  identifiers and characters. The lexer only skips the byte-order mark.

### Running: tests

| Suite | After phase | Tests | Passed | Pending | Semantic error | Crash | Failed | Other |
|-------|------|-------|--------|---------|----------------|-------|--------|-------|
| 2.6 | 1 | 2333 | 51 | 1521 | 621 | 125 | 6 | 9 |
| 2.6 | 2 | 2333 | 178 | 1521 | 396 | 105 | 108 | 25 |
| 2.6 | 3 | 2333 | 335 | 1241 | 572 | 111 | 55 | 19 |
| 2.6 | 4 | 2333 | 677 | 968 | 397 | 128 | 91 | 72 |
| 2.6 | 5 | 2333 | 807 | 716 | 402 | 234 | 100 | 74 |
| 2.6 | 6 | 2333 | 1478 | 8 | 370 | 30 | 272 | 175 |
| 2.6 | streams | 2333 | 1507 | 5 | 342 | 30 | 265 | 184 |
| 4.2 | 1 | 2600 | 52 | 1698 | 691 | 142 | 6 | 11 |
| 4.2 | 2 | 2600 | 184 | 1698 | 448 | 129 | 114 | 27 |
| 4.2 | 3 | 2600 | 341 | 1413 | 629 | 135 | 60 | 22 |
| 4.2 | 4 | 2600 | 686 | 1117 | 463 | 154 | 102 | 78 |
| 4.2 | 5 | 2600 | 816 | 783 | 526 | 281 | 114 | 80 |
| 4.2 | 6 | 2600 | 1531 | 16 | 523 | 40 | 315 | 175 |
| 4.2 | streams | 2600 | 1571 | 7 | 485 | 41 | 313 | 183 |
| 4.2 | generics, steps 1 and 2 | 2600 | 1584 | 7 | 477 | 33 | 313 | 186 |

In the last row, "Other" is 75 timeouts, 63 without a result, 27 not
applicable, 9 to be inspected by hand and 12 with syntax errors. Passed, by
chapter of 4.2:

| C2 | C3 | C4 | C5 | C6 | C7 | C8 | C9 | CA | CB | CC | CD | CE |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| 25/30 | 205/392 | 263/389 | 87/102 | 62/104 | 33/66 | 80/144 | 186/259 | 41/79 | 39/49 | 72/121 | 72/177 | 228/254 |

And in the annexes: CXA 91/173, CXB 11/41, CXC 3/19, CXD 13/44, CXE 0/12,
CXF 3/20, CXG 5/29, CXH 3/4; class A 56/73.

**B tests** (4.2, 1459 tests): 430 passed (398 after phase 6), 447 found
only some of the errors, 443 found none, 59 reported an error on another line,
47 crashed, 19 pending, 14 timed out. One test was lost, B71001L: it has a task
body in a generic declaration, and there is now a second message about it.

No test that passed after an earlier phase was lost. The passing tests are in
`testsuite/ACATS/expected_pass_26.txt` and `expected_pass_42.txt`. The rise in
"Failed" after phase 2 is tests that used not to compile. "Other" after phase 4
includes 23 that report themselves not applicable, 15 (4.2) or 14 (2.6) that
ran out of time, and 30 or 27 that stopped without a result.

After phase 3, of the 418 simple tests in chapters 2 to 6 of 4.2, 232 passed
(132 after phase 2). The rest: 68 semantic errors, 46 pending, 40 failed, 21 crashes and 11
others. The largest groups are private types with discriminants and variant
parts, bounds that depend on a discriminant, aggregates, and slices as
`in out` arguments.

### What blocks the most 2.6 files

"Not yet supported", by number of files (a file can count more than once;
counted before private types with discriminants were added to the list):

| Files | Construct | Files | Construct |
|---|---|---|---|
| 415 | `use` of a package declared locally | 164 | package renaming |
| 363 | tasks | 103 | protected units |
| 338 | allocators | 85 | formal `(<>)` types |
| 264 | generic subprogram instantiation | 62 | subunits |
| 227 | `.all` | 58 | variant parts |
| 218 | generic subprograms | 54 | body stubs |
| 188 | `select` | 40 | `abort` |
| 178 | `delay` | 36 | `raise;` |
| 175 | representation clauses | 24 | decimal types |

First semantic error or crash after phase 3, by number of 4.2 tests:

| Tests | Message | Needs |
|---|---|---|
| 93 | Type `FILE_TYPE` is not visible | the I/O packages |
| 160 | Module `DIRECT_IO`, `SEQUENTIAL_IO`, `INTEGER_IO` ... not found | the I/O packages |
| 58 | `Ada` or `System` is not visible | library units |
| 43 | operand not resolved | several causes; see "Bugs" |
| 25 | operation not resolved | discriminants, `T'Size`, formal types |
| 22 | construct is ambiguous | fixed-point `*` and `/`, derived types |

The two tables above are history: phase 4 added the I/O packages and phase 5
allocators, `.all` and generic subprogram instances. After phase 5, by number
of 4.2 tests:

| Tests | Not yet supported | Tests | First error in the others |
|---|---|---|---|
| 310 | tasks | 96 | a discriminant ("Missing actual for ...") |
| 164 | representation clauses | 79 | name not defined in a package |
| 106 | protected units | 60 | "use of operation not resolved" |
| 82 | variant parts | 55 | "construct is ambiguous" |
| 43 | body stubs | 48 | library unit not found |
| 33 | decimal types | 27 | attribute missing for a derived type |
| 22 | `goto` | 26 | index constraint on a type not seen as an array |

18 tests (4.2) time out, most of them already in phase 4: AD7101A and its
neighbours declare a type with the bound `System.Min_Int`.

After phase 6, by number of 4.2 tests: 47 need `SPPRT13`, whose source is a
`.TST` file that needs macro substitution (and then address clauses); about 85
need a missing library unit; 19 "not resolved"; 18 "construct is ambiguous"; 13
"use of operation not resolved"; 12 "Type of object not defined"; 11 "use of op
/= not resolved". The rest are in small groups.

## How the strict parser works

* `ada_parser/ada_strict_lex.l`, `ada_strict.y`; build with
  `make -C ada_parser/build`, then gprbuild. 466 rules (ayacc's limit is 1000),
  10 shift/reduce conflicts, all correctly resolved by shifting, and no
  reduce/reduce conflicts. Check `ada_parser/build/ada_strict.verbose` after
  any change.
* It builds the same trees as `ada202x.y`. The plan was to move shared helpers
  into an Ada package first; instead the strict grammar has its own, so the
  dialect was not touched.
* **Case.** Names are case sensitive in the rest of the system, so
  `PSC.Syntax.Canonical_Spelling` maps each identifier to the first spelling
  seen. The dialect's lexer calls `Note_Spelling`, so the spellings in
  `aaa.a2i`, parsed first, win. Attribute names are entered at the start.
  Consequence: messages show the first spelling, not always the user's.
* **Suffixes.** `.ads .adb .ada .a .am .au .dep` for files named on the command
  line, but only `.ads` and `.adb` when searching directories, because an `.a`
  file there is usually an object library.
* The driver takes the strict parser as the optional parameter
  `Strict_Ada_Parser`, so the other four languages' main programs are unchanged.
* **Context clauses.** `Library_Units.Take_Needed_Units` gives strict units the
  clauses of their spec and ancestors. The semantic phase already combined a
  package body's clauses with its spec's.
* **`use` in a declarative part** is hoisted to the whole library unit. That is
  wrong in principle (too much becomes visible) but works for library packages.
* `use type` is ignored: operators are found through their operands' types.
* Numeric types, enumerations, arrays, exceptions and `raise` are turned into
  `A2X.*` instances, as in the dialect. Multi-dimensional arrays become arrays
  of arrays.
* A sign applies to the first term, so `-7 mod 4` is `-(7 mod 4)`. The dialect
  still binds it to the operand.
* Obsolescent replacements (RM J.2) `!`, `:` and `%` are accepted.
* Known looseness: the subtype in a discrete range
  `T range A .. B` is dropped except in loops and array indexes; defaults of
  formal subprograms are ignored; most pragmas are ignored; `goto` labels are
  parsed and dropped. B tests (which must be rejected) have not been tried.

## Package Standard and strict units

* A strict unit is marked by the import `Standard.*`, which the parser adds.
  `Symbols.Is_Strict_Ada_Region` tests for it, so the dialect is unaffected.
* **Lookup.** A strict unit sees its own scopes, then `Standard`, then `use`
  clauses, and nothing else. Until the end of phase 5 the last two were
  wrongly the other way round; what a `use` clause makes visible is outside
  `Standard` and hidden by it. Overloadable names (`True`, operators) of both
  are seen. Known gap: an overloadable name in `Standard` should also hide a
  type or object of that name from a `use` clause. The dialect sees its imports, `A2X.Core` and
  `A2X.Containers`, then `Standard`. Units under `A2X` never see `Standard`.
* In a strict unit a plainly named call no longer finds an operation declared
  next to a universal type, so `Println ("abc")` needs
  `A2X.Core.Univ_String.Println`.
* Only literals and other values of universal types convert implicitly.
* Subtype bounds are hidden constants; see `subtype_bounds.md`.
* Operation names cannot start with a quote, so the literal `'A'` of a user's
  enumeration type is the function `@A'`.
* A multi-dimensional array is an array of rows.
* A relational operator becomes a call of `"=?"`. A user-defined `"="` is
  ignored for now.
* `Integer'Image` returns `String` with the leading blank; the dialect's
  still has none.
* An internal compiler error now gives its file and line.

## Exceptions and checks (phase 3)

* **Failures become exceptions.** The interpreter raises a host exception with
  `Raise_Predefined_Exception`; division, overflow, index, range, length and
  null failures arrive in the program as `Constraint_Error`. Handlers are
  chosen by exception identity in the innermost enclosing block.
* `Interpreter.Strict_Ada_Checks` is set when any strict file has been parsed, so
  it then applies to dialect units in the same program too. Only then do integer `+`, `-` and `*` check for overflow (`*` used to print a
  message and return the largest integer), and arrays do not grow.
* A failed assertion in the program raises `Assertion_Error`; one inside
  `aaa.a2i`, the precondition of a predefined operation, raises
  `Constraint_Error`.
* An exception that is not handled prints one line and gives exit status 3.
  The dumps made while raising appear only with `-debug`.
* The front end must not run code early that can raise (`Might_Raise`), or the
  exception would escape the handler. So such expressions are not folded.
* The range, length and index checks are described in `subtype_bounds.md`.
* **Trees that were visited.** `Copy_Tree` also copies the results of the
  semantic pass, so nodes added inside such a copy are never resolved. The
  message is misleading ("indexing has no interpretation"). Use
  `Unresolved_Copy` in `psc-trees-semantics-strict_ada.adb`, or copy first.
* Real conversions go through the universal types. The operand is copied before
  it is resolved, because a value already resolved as universal does not get
  an implicit conversion.
* `False .. True`, and conditions made only of literals, are qualified with
  `Standard.Boolean` by the parser, since nothing else gives them a type.

## Generic units, local packages and use clauses (phase 4)

* **Generic units** are expanded like macros: an instance is a copy of the
  declaration and body with the actuals declared in front, analyzed where the
  instance is (`psc-trees-semantics-instances.adb`). Names in the copy are
  looked up from the generic unit first, by `!!n` (`Symbols.Direct_Name`).
* **Local packages** (`Block_Stmt.Package_Tree`) are a block whose
  declarations live in the enclosing frame, so each call of the enclosing
  subprogram has its own.
* **Private types.** After the package specification the full type is used
  everywhere (`Complete_Private_Types`), also for code generation. What a
  program may do with it outside the package is checked separately; see
  "Views of private types" below.
* **`use`**: all packages used are searched, and overloads are combined.
  `Num_Visible` ends the visible part of a region. A clause in a declarative
  part belongs to its region; see `rm_8_4_use_clause_scope_plan.md`.
* When overloads come from several packages, the type region that belongs to
  the first of them must not be kept for a local operation that is chosen. It
  gave the call the static link of a library package, and the operation then
  read its variables from the wrong frame.
* **Library units** are taken in the order the `with` clauses need. The body
  of a library package is analyzed after all specifications it needs
  (`Finish_Second_Pass`), and code for the specification no longer generates
  the body at once.
* The units of `lib/ada_rts` are found by file name, after the directories of
  the user and `-I`. A renaming such as `Text_IO` is a unit of its own.
* Expressions in strict Ada are sequential. The engine evaluates operands of
  a call in parallel in the other languages, which made programs with side
  effects unpredictable, and long chains of `&` exceed the nesting limit.
* Names of operations that the front end calls, such as `"create"`, are
  quoted, since an operation of the user cannot hide those.

### Assignment keeps the object

* An assignment to a record, or to an array if the length does not change,
  replaces its components and keeps the object
  (`Assigned_In_Place` in `psc-interpreter.adb`, also used by compiled code). The
  object must stay, since a variable of type `T` that is passed to a parameter of type
  `T'Class` is wrapped in a temporary class-wide object that points to it. When
  the object was replaced, the variable pointed to storage that had been
  released after an assignment in the called subprogram (`class_wide_in_out`).
  The same holds for renamings of components, and for elementary parameters, whose
  address is used when they are copied back (`parameters_by_copy`).
* The tags are compared for a class-wide target (5.2 (10)) by the actions
  `Note_Tag` and `Check_Tag`, before the old value is finalized.

### Parameters that are conversions or slices

* `P (T (X))` for `out` and `in out`: if `T` has the same representation as
  the type of `X`, the actual is a view of `X` (`View_Of_Variable`).
  Otherwise, and for a slice, `With_Copy_Back` puts the call in a block with a
  temporary that is copied back. The information of the original call becomes
  `Replaced_Call_Info`.
* A component of an aggregate also counts as a variable, so
  `View_Of_Variable` must be used only for parameters. Otherwise it drops the
  range check of the component.

### Input and output

* `lib/ada_rts/host_io.ads` declares the built-ins, which are in
  `psc-interpreter-host_io.adb` (text files, numbers, clock) and
  `psc-interpreter-element_io.adb` (sequential and direct files). An
  `External_Name` that starts with `#` names a built-in.
* A built-in returns a status: a negative number, or the first character of a
  text. `Host_IO.Check` raises the exception.
* The `Text_IO` of GNAT has preconditions about the mode of a file. They must
  be ignored, or they hide its own checks that raise `Mode_Error`.
* `Stream_IO.Reset` to `Out_File` does not truncate the file, so an element
  file starts with its number of elements.
* Element files are kept in memory while open. Values are written according
  to their type descriptor, so any type works except class-wide types.
* `Calendar.Time` is UTC, as a number of nanoseconds since the start of 2150,
  which fits in 64 bits for the years 1901 to 2399. `Calendar.Split` and `Time_Of`
  use the time zone of the host at that date (`#host_utc_offset`). A local time that is
  skipped when summer time starts is taken as winter time. Leap seconds are not
  supported, as 9.6.1 (89/2) allows. `Duration` has 64 bits too, in units of a
  nanosecond, so a difference of more than 292 years raises `Time_Error`;
  `Calendar.Arithmetic` does not have that limit.
* Tests that need more than one program run, such as CE2108E and CE2108F,
  fail because the runner gives each test an empty directory.

## Access types (phase 5)

* An access value is the address of the *word* that holds the designated
  object, so `X'Access`, `new T` and a component all look the same. Null is the
  engine's null. This replaces the boxed "aliased objects" of the first design.
* Bits above 2**47 hold the generation of the heap cell, so using a
  freed cell raises an exception instead of reading another object. The
  largest generation marks an alias of a declared object, which cannot be freed.
* Heap cells are in `psc-interpreter-heap`. Objects of a local access type live
  until the program ends; they are finalized then, not when the type goes out of
  scope, unless their `Finalize` is declared in a subprogram: then they are
  finalized when it is left.
* A value of an access-to-subprogram type is called through `Target_Value`.
  Comparing two of them (`F = G`) is not supported.
* `Z.all := (others => 'x')` is not supported when the designated type is
  unconstrained.

## Tagged types (phase 5)

* **Layout.** The components of the parent come first, then the extension, in
  one flat object. A tagged type is always a large object, even with one
  component. The engine's own scheme, a parent object in component 1, is for
  the dialect; the "constructor" rule for extensions is off for tagged types.
* **Class-wide objects** hold the specific object and its type. A view
  conversion shares the object; assigning through one replaces only the
  components of the target type.
* **Dispatching** with several controlling operands compares their tags and
  raises `Constraint_Error` if they differ.
* **Interfaces** are abstract modules. The first interface that an interface
  extends is its parent, and the others are implemented. A type that implements
  an interface can number its operations differently, so `X in Iface'Class` and
  `Iface'Class (X)` use a table in the type descriptor (`Interface_Views`) with
  a view of the type for each interface. An assignment of a whole object
  through such a converted view is not seen in the original.
* **Private types.** The partial and full view share one symbol. When the
  operations in the visible part are analyzed, the full type has not been, so
  they wait in `Deferred_Operations` until it is.
* **Views of private types.** The full `Type_Decl` keeps the private declaration
  as `Partial_View`, which is not analyzed. The declarations of the private part
  that the parser moves into the visible part have `From_Private_Part`.
  `Hidden_View (T, Region)` returns the partial view if `T`, or a type from
  which it is derived, is private in `Region`; `View_Region` is the region being
  analyzed. For such a type there are no literals, aggregates, components other
  than discriminants, attributes of scalar types and arrays, predefined
  operators other than `"="`, or conversions other than between types derived
  from each other. An assignment to a limited one is an error. A component
  inherited from a type that is not private here is visible in a private
  extension (`Is_Hidden_Component`).
  * Only what is *written* is checked. The front end itself adds literals,
    comparisons, conversions and assignments that see the full type, so
    `Is_Written` marks the constructs written by the user, and `Sees_Full_View`
    or `Is_Predefined` those that are added. If a copy of a tree loses the mark,
    then an error is missed, but a correct program is not rejected.
  * An operation in the private part that might override an inherited one can be
    named from outside (`May_Override`); this is not exact.
  * Not checked: the initialization of a limited object by a copy, and whether
    an actual type is of the kind that a formal type like `range <>` requires,
    which is not checked for other types either.
* **Inherited operations.** `Pkg.Op (X)`, where `Op` is only inherited by a type
  of `Pkg`, becomes `Op (X)` with `Op` looked up through the operand types.
  Untagged derived types find the operations of all their ancestors, unless
  overridden (`Is_Overridden_For_Derived_Type`). Limit: if `procedure P (X : E;
  Y : D)` has both a type `D` and its derived type `E`, a type derived from `E`
  wrongly inherits it with both parameters replaced.
* **Implicit operators.** `P."+"` need not be declared in `P`: it can be the
  predefined one, or an inherited one, for a type of `P`. In a renaming or a
  call, first the declarations in `P` are tried, then the operators found where
  the types of the parameters or operands are declared (`Implicit_Operation`,
  `Found_With_Types`), and never what is directly visible, which is often the
  very operator being declared. A renaming of a relational or logical operator,
  `"**"` or `"&"`, also as actual parameter of an instance, is an expression
  function (`Operator_Renaming`), so for these the constraints of the
  parameters in the renaming are checked, rather than those of the original.
  An operation of a derived type hides one inherited from its parent, wherever
  the two are declared (`Is_More_Derived`).
  In an instance, a formal subprogram hides one that is found through the types
  of the operands (`Hides`). A formal `"<"` with the default `<>` means the
  operator declared with the type, if none is directly visible, since `use type`
  is not looked at; the predefined one is the last choice.
* A component of an untagged record type is compared with the predefined `"="`,
  even if the user declared another.
* Type conversions have a type as prefix, not an operation. The pass before code
  generation must not visit it.

* **Freezing.** Since the parser moves the full declaration of a private type or
  deferred constant to the end of the visible part, what comes before it in the
  source can use it. `Check_Object_Freezing` and `Check_Type_Freezing` report the
  uses that are illegal because they freeze it (RM 13.14(17)): objects, derived
  types, extensions, actual parameters, and values that are computed. They
  compare the position of the use with those of the two declarations; what is
  declared in an instance counts as being where the instance is. The actual for
  a formal incomplete type (`Is_Incomplete`) is not frozen, nor is anything by a
  default expression or an expression function.
  * A constrained subtype, `subtype S is Priv (2)` or `Acc (2)`, freezes nothing,
    but the parser makes a hidden object `S@Constraint` for it, which has to be
    left out. Seven correct ACATS programs were rejected before that.
  * What is declared in a generic unit is checked as well, apart from its formal
    part.
  * After an error, an expression can contain itself, so the search in values and
    types needs a guard (`Enclosing_Values`, `Being_Checked`).
  * Not reported: `X : Boolean := Priv'Size > 0`.
* **Private part of a package.** Its operations are analyzed like those of the
  visible part, so that the rest of the package can use them. `Num_Visible`
  tells them apart (`Is_In_Private_Part`). The copy in the module of a tagged
  type must be an ordinary one, to override an inherited operation. For another
  type it is hidden, except for `"="`.
* **Equality.** Since Ada 2012, the `"="` that is declared for a record type is
  used for components of that type even if it is not tagged, and for a private
  type that it completes, even if it is declared in the private part (RM 4.5.2).
  `Equality_Op` in the type descriptor records it. C452001 of ACATS 2.6 expects
  the older rule and now fails; that of 4.2 passes. GNAT agrees with 4.2.
  Two cases are still wrong. A record type declared directly in a subprogram
  uses the predefined `"="` when it is a component. For a package declared
  within a subprogram, a private `"="` of a type that is *not* a record is
  used by clients, and should not be. The simple changes for these two broke
  `Ada202x/derived_types` and `Ada2Y/generics`.
* **Tags in conversions.** `A'Class (X)`, where `X` is a parameter of type `A`,
  must dispatch on the tag of the object, not on `A`. The header of a tagged
  object names its real type, and a class-wide value made from a view takes
  the type from there (`Class_Wide_Type_Of`). Copying to an object of an
  ancestor type gives it the tag of that type.
* `T'Base` is a hidden subtype `T@Base` without the constraint
  (`Strict_Ada.Base_Subtype`).

## Finalization (phase 5)

* `Ada.Finalization` has no special syntax. The type descriptor records which
  operations are `Initialize`, `Adjust` and `Finalize`, and whether any part is
  controlled. `Lifetime_Op` instructions register objects on a stack for each
  server; leaving a scope, normally or by an exception, finalizes down to a
  mark. Library-level objects are finalized at the end of the program. If an
  exception stops an initialization, the parts already done are finalized; see
  `ada_finalization_plan.md`. `ada_exceptions_and_finalization.md` is an overview.
* This runs for **every** language, so it has to cope with objects no Ada unit
  could make. A class-wide object of the dialect can hold a small value, which is
  not an address; following it broke every ParaSail program at exit until
  the five suites showed it.
* Differences from Ada: `A := Make (7)` leaves out one Adjust and Finalize
  (allowed, RM 7.6(21)); temporaries in a condition are finalized after the
  whole statement; `Initialize` of a component sees a temporary address;
  components of multidimensional arrays are not covered; running a main program
  twice interactively finds the library objects finalized.

## Containers, strings and numerics (phase 5)

* `Ada.Containers`: `Vectors`, `Ordered_Maps`, `Ordered_Sets`, `Hashed_Maps`,
  `Hashed_Sets` and the `Indefinite_` form of each, which is a renaming, since
  elements are stored the same way. Also `Ada.Iterator_Interfaces`.
* `Ada.Strings`: `Fixed`, `Bounded`, `Unbounded`, `Maps`, `Maps.Constants`,
  `Hash` and the case-insensitive functions. `Ada.Numerics`:
  `Generic_Elementary_Functions` and `Elementary_Functions`.
* Indexing and iteration aspects are kept as hidden names such as
  `T@Constant_Indexing`; `Expand_Loop` turns `for E of C` into a loop over
  cursors, and `Expand_Quantified` does the same for `for all E of C`. Not
  handled is `X : T := V.Constant_Reference (C)` without `.Element.all`.
* Limit: `Empty_Map` and `Empty_Set` are functions.
* The bounded containers are generated from the unbounded ones by
  `build/make_bounded_containers.py`; run it after changing one of those. See
  `rm_a_15_missing_library_units_plan.md`.
* Aggregates evaluate the value of each component separately, as Ada requires,
  but `(1 .. 3 => Next, others => Next)` evaluates `others` first.
* Speed (debug build): about 0.24 ms for each `Append`; 5000 inserts in an
  ordered map take 0.9 s, and sorting 5000 elements about 5 s.

## Tasks and protected objects (phase 6)

* **Not the engine's threads.** The plan was to map tasks to concurrent objects
  and queued operations. Those give no way to wait for one of several entries,
  to abort, or to block without holding a server. So each Ada task is a host
  task of its own, with its own server index and stack chunk
  (`interpreter/psc-interpreter-tasking`, `-task_builtins`). Once a program has
  a task (`Tasks_Are_Used`), servers no longer steal threads. Compiled programs
  do not set that flag yet.
* An `accept` body is a procedure, and so is an entry body. **The caller runs
  the body** while the accepting task waits, so parameters need no copying
  between stacks. `Rendezvous_Info` links the two.
* The parser declares hidden names: `T@Unit`, `T@Self`, `T@Body`, `T@New`,
  `T@Set_Self`, `T@Master`; for each entry `T@Index@e`, `T@Family@e`,
  `T@Open@e`, `T@Count@e`, `T@Call@e`, `T@Op@e`, `T@Do_Requeue@e`,
  `T@Requeue@e`; and for protected types `T@Body@e` and `T@Barrier@e`.
  `Strict_Ada.Find` finds them.
* Masters are identified by the address of an object in the master's frame.
* `abort` sets `Abort_Pending`, which `Check_Abort` tests at the tasking
  operations and the interpreter tests at each call. A `select ... then abort`
  uses the same mechanism.
* Entries renamed as procedures work since `procedural_iterators_plan.md`, synchronized
  interfaces since `rm_3_9_4_synchronized_interfaces_plan.md`.
* Missing: `'Access` of a protected operation, overloaded entries, entry calls through some
  dereferences, interrupt handlers, and the effect of priorities. Failed
  activation and dependence on an outer master are not always right (C93*,
  C39008*).
* The order of output from different tasks varies from run to run. Keep it out
  of expected outputs.

## Subunits (phase 6)

`Ada_Strict_Subunits` replaces each body stub by the text of the subunit before
lexing. Markers `$$n$$` in the text switch the file and line for messages. The
context clause of the subunit becomes use clauses in the body
(`Note_Subunit_Context`, `Add_Subunit_Uses`).

## Variants, constraints and derived types (phase 6)

* A component of a variant part has a presence condition
  (`Obj_Decl.Tree.Presence`). `Expand_Record_Aggregate` evaluates it to choose
  the components an aggregate must give.
* An access subtype with a constraint has the operations `S@Fits` and
  `S@Checked_Access`. Constraints that depend on a discriminant are kept in
  `Obj_Decl.Tree.Constraint` and filled in by `Replace_Discriminants`.
* The bounds of `others` come from the target object (`With_Object_Bounds`), a
  slice (`Add_Slice_Bounds`), the discriminants, an extended return, or the
  context of a conditional expression (`Set_Array_Bounds.Add_Prefix`).
* `S@Constraint` for a subtype of a type that is still private or incomplete
  moves behind the full type (`Defer_Constraints` in the parser), and an access
  type behind its designated type if that is completed later
  (`Defer_Access_Types`).
* **How often a default is evaluated.** The default of an array component is
  evaluated once only if `Is_Evaluated_Once` says so. Getting this wrong is
  quiet: an array of tasks shared one task, and an array of controlled objects
  was initialized once but finalized for each component. A `T@Init` function
  looks like an enumeration literal to that test, since both are defined by an
  aggregate.
* Values of untagged derived types with different descriptors are compared by
  component.
* `T'Class` can be named before the full type of `T` is analyzed. It was a copy
  of the incomplete type whose `Enclosing_Type` stayed null, so class-wide
  operations of a private type never reached its module and `Obj.Op` failed.
  `Copy_Deferred_Operations.Complete_Class_Wide_Type` completes it.
* An operation table can have empty slots in strict Ada (the inherited `"=?"` of
  a private extension). `Finish_Cur_Inst_Param_Info` skips them.

## Operators, literals and expressions (phase 6)

* A user-defined operator hides the predefined one only for the same
  `U_Base_Type` (`Calls_Strict` in `Compare_Interps`).
* `P."+" (X, Y)`: `P` might not have been parsed yet, so this is resolved in the
  second pass. A declared operator is tried first (`User_Operator_Call`), then
  the predefined one. A trial must not report errors: the second interpretation,
  as `P."+" () (X, Y)`, did, until calls being tried stopped looking for it.
* Fixed-point `*` and `/` go through `Fixed_Product` to a universal real.
  Decimal types are `Fixeds (Delta; Digs)`, and `from_univ` truncates for them.
  Ordinary ones are `Fixeds (Delta; 0; Small)`; see `rm_3_5_10_small_plan.md`.
* The parser does `goto`: a statement list with labels becomes two nested loops
  and a variable `Next@N`.
* A tree that has been visited must be copied with `Unresolved_Copy` before it
  is put somewhere else, above all into a lambda.
* A tag is the index of the type descriptor (`A2X.Core.Tags`).
* `A2X.Core.Univ_Real.As_Real` keeps a fixed-point target type from being pushed
  into a universal expression.

## Errors in illegal programs (phase 6)

* The grammar accepts more than Ada does. Its actions leave marks
  (`Mark (Kind, Pos, Name)`) for things such as `return`, a label or `accept`.
  The enclosing construct takes them back and complains about those that do not
  belong (`Complain_After`, `End_Of_Body`, `Check_Select`, ...).
* After a `Legality_Error` the analysis goes on, but no code is generated.
  Syntax errors still end the compilation before the semantic pass.
* Files parsed only because they are in a searched directory must not count. An
  illegal neighbor broke a correct program until each searched file got its own
  count (`Num_Legality_Errors`).
* `with` of a unit that does not exist, and `use` of a package without a `with`,
  used to be accepted silently. `Library_Units.Take_Needed_Units` reports both.
* An exception in a grammar action shows as "Fatal syntax error".
* **A generic unit is analyzed once by itself**, even if it is never
  instantiated, as a hidden instance `G@Sample` with made-up actual parameters
  (see "Step 1 as built" in `ada_generic_sharing_plan.md`). Whether an actual
  matches the kind of its formal is not checked yet.
* A `use` clause for a package without a `with` is not reported if the context
  clause also uses a user's package, which might contain it (BA1101G, BA1109A).
* Not checked: representation clauses (size too small, duplicates, placement),
  freezing, duplicate declarations, equality of limited types, assignment to a
  discriminant, and conformance between a package and its body.

## Run-time library added in phase 6

`Ada.Containers.Doubly_Linked_Lists` and the sorts; wide and wide-wide strings
(generated by `build/make_wide_strings.py`, to be run after changing the units
for `String`); complex and random numbers; `Ada.Decimal`; `Ada.Real_Time`; the
task packages; `Ada.Tags`; `Interfaces`, `.C`, `.C.Strings` and `.Fortran`; and
`System.Storage_Elements`.

**Missing, by number of 4.2 tests that stop there:**
`Text_IO.Editing`
(12), `Interfaces.COBOL` (8), `Asynchronous_Task_Control` (5), `Wide_Text_IO` and `Wide_Wide_Text_IO` (5), queues (4),
`Interfaces.C.Pointers` (4), `System.RPC` (3), `Directories` (3),
`Environment_Variables` (3), `Storage_IO` (2), and `Command_Line`, `Locales`,
`Calendar.Formatting`, `Task_Termination`, `Indefinite_Holders` and
`Tags.Generic_Dispatching_Constructor` (1 each).
Added since then, 2026-12-29: `Directories`, `Command_Line`, `Calendar.Formatting`, the queues and
`Indefinite_Holders` (see `rm_a_15_missing_library_units_plan.md`).
Added 2026-12-31: `Bounded_Indefinite_Holders`.

## Streams

`Ada.Streams`, `Ada.Streams.Stream_IO`, `Ada.Text_IO.Text_Streams` and the
attributes `'Read`, `'Write`, `'Input`, `'Output`, their `'Class` forms and
`'Stream_Size` were added on 2026-12-26.

* **One generic routine for all types.** `T'Write (S, X)` becomes a call on
  `A2X.Core.Stream_Support` (in `lib/aaa.a2i`), instantiated with `T` and the
  type of the stream access value. The work is done in
  `interpreter/psc-interpreter-streams.adb`, which walks the value guided by
  its type descriptor, and writes to the stream by a dispatching call on
  `Read` or `Write`. So there is no code for each type, and class-wide output
  works from the tag.
* **What the type descriptor needed:** `Stream_Ops` (the user-defined
  attributes), `Root_Stream_Ops`, `Init_Op` (default initialization, for the
  object that `'Input` and `'Read` fill), `Present_Op`, `Num_Discriminants`,
  `Has_Default_Discriminants` and `Stream_Bytes` (the size of a scalar).
  `Find_Stream_Ops` in the dynamic semantics fills them in.
* **Hidden operations.** `for T'Read use P;`, or the aspect `Read => P`, makes
  `T@stream_read`. In a package these go after the other declarations, because
  an aspect can name a subprogram that is declared later. `T@Present` tells
  whether a component of a variant part exists.
* These operations are copied into the module of a record type only if the
  program uses `Ada.Streams`, and for a type declared in a subprogram only if
  it has a discriminant or a tag. Copying them always made a race in
  programs whose tasks call one subprogram at the same time:
  the operations of such a type use a single recorded frame for each routine.
* **Sizes.** The size of a record is the sum of those of its components, each at least one word; that of a class-wide object
  comes from a hidden dispatching operation, `@Class_Size` (see `rm_a_18_32_bounded_indefinite_holders_plan.md`).
  `'Size` of a static discrete subtype is now the smallest number of
  bits, `'Object_Size` is rounded up to 8, 16, 32 or 64, and scalars are
  streamed in `'Stream_Size` bits. `Integer` takes 8 bytes, so files are not
  the same as those of a compiler with a 32-bit `Integer`.
* **The representation aspects** (`Size`, `Stream_Size`, `Alignment` and so on)
  now do the same as the attribute definition clauses.
* **Limits.** A user-defined attribute of a scalar or array type is not called
  when that type is a component (CDD2A03). `'Read` does not check the range or
  constraint of what it reads. A null multidimensional array does not keep all
  its bounds. `Stream_Size` has no effect for real types. A type declared in a
  subprogram that several tasks execute at the same time is not safe to
  stream. Not available: `External_Tag` clauses (CD10002), and derived types whose
  new discriminants constrain those of the parent (CDD2A01, CDD2A02).

Found and fixed on the way, though not about streams:

* **Arrays with controlled components.** `(others => F (X))` put one value in
  every component without `Adjust`, so an array of `Unbounded_String` failed at
  the end of its scope. Now `Array_Aggregate` wraps each component in a call on
  `A2X.Core.Controlled_Support."copy"`, which adjusts it. The operations that
  build an array take over their operands (`Builds_Array`). Slices,
  concatenation and assignment to a slice adjust and finalize too. In
  `Ada2Y/arrays/controlled_components.adb` each `Adjust` has its `Finalize`;
  GNAT may make fewer copies.
* **`"="` of a component type.** If the type had several `"="`, such as those of
  `Unbounded_String` with a `String`, equality of arrays called the last one.
  Only one whose two operands have the type counts now.
* **A renaming that completes a declaration** (`procedure P renames Q;` after
  `procedure P;`) becomes a body that calls `Q`
  (`Instances.Make_Body_Of_Renaming`). It used to fail with "Compiled code not
  available" if a call came first.
* `use Stream_IO;` is found when `Ada.Streams` is used.
* `Standard.Long_Long_Integer` exists. It is a type of its own with the range of
  `Integer`. The expected output of two tests has another serial number for a
  type because of it.

## Ada 2022 features added late

ACATS 4.2 has no test for either of these, so its results did not show that they
were missing. Both were added on 2026-12-26:

* **Procedural iterators** (5.5.3), `for (X) of Iterate (1, 4) loop`. See
  `procedural_iterators_plan.md`.
* **`Global` and `Global'Class`** (6.1.2). See `global_aspects_plan.md`. The
  units of `lib/ada_rts` have the aspects of the RM. When adding a unit or an
  operation to the library, copy its `Global` and `Use_Formal` from the RM too.

Many others followed; `ada_2022_gaps.md` lists what is done and what is missing.

## Known gaps after phase 6

* **"Large object has null region chunk"** stops about two tests in each full
  run of the ACATS, never the same ones, and never when they are run alone. It
  has happened since phase 6, so it is a race in the management of storage.
* **Intermittent.** C93005C and C93005E pass in some runs only.
  C954015 hung in about one run of six, and CXD3003 ran out of
  tasks once. Neither is in the list of expected passes.
* **Address clauses** (`for X use at A`) are accepted and have no effect, since
  there are no machine addresses. About 50 CD50* tests fail for this reason, on
  purpose: making `'Address` echo the clause would pass them without
  implementing anything.
* Checks that are not made: overflow in types narrower than 64 bits, access
  parameters after a call (C64104H to O), allocators with a constraint
  (C48007*), accessibility levels.
* Renaming a slice makes a copy, and sometimes stops code generation (C85006*).
* In an instance, a formal `"<"` also captures `"<"` on other operands if the
  actual type is the same type. The run-time library avoids it.
* `type Ac is access P` is an error ("Parameters to module instantiation not
  all compile-time known") in the package of the private type `P` if its full
  type, further down, is an enumeration type (B74103G, B74103I).
* `X'Access` of an `in` parameter, even one of a tagged type, designates a place
  that holds the parameter during the call, not the actual object. So
  `Container'Unchecked_Access` in two calls gives two values, and cursors that
  are records with such a component are not equal (C458A01). The containers of
  the run-time library do not depend on it. The same holds for `'Address`.
* An instance that has the same name as a variable in the body of the generic
  unit hides it: `package L is new Ada.Containers.Doubly_Linked_Lists (T);`.
* `'Reduce ("+", 0)` in an actual parameter of an instance is not resolved.
* An operand of a type derived from Boolean is accepted where Boolean is
  expected, `B := S;`.
* An expression function in the visible part cannot use a deferred constant
  ("Object not yet assigned a location"). In a package within a subprogram, a
  constant is unknown there and in a formal parameter's default.
* `'Value` for a character type in an instance raises `Constraint_Error` ("not an
  enumeration literal", C35507E).
* A private primitive is overridden even where it is not visible (C392D01).
* `pragma Import`; `'Digits` and `'Delta` of a subtype with
  reduced accuracy; `X'Constrained` for a deferred constant (C74208B).
* CXC7004 (task attributes) compiles since 2026-12-29, but does not finish.
* A subprogram is limited to 32,000 instructions (CXA3005, CXA3007).

## Running programs

`-run` runs the last library-level procedure without parameters in the last `.adb` file. If
there is none the exit status is 2. The words after it are the arguments of the
program (`Ada.Command_Line`), whatever they look like; the flags of `a2xi` come before it.
After `-command P` the words are the parameters of `P`, if it has any, and the arguments as
well. `-command` alone means `-run`, and `-run` means `-command` if there is no `.adb` file. An
exit status set by the program is that of `a2xi`, unless the program ends with an
unhandled exception (3) or was not run (1 and 2).

A compiled program uses its real arguments and name. But library packages are
elaborated by the compiler, so a constant of a package that is initialized with
`Argument_Count` has the value from the time of compilation, which is 0.

## Bugs found and fixed

* A child package could not read or update the variables of its parent. Its type
  descriptor did not refer to that of the parent, which is now its enclosing
  type (`psc-trees-semantics-dynamic.adb`).
* A constant of a package whose value depends on a variable of the package,
  `C : constant Integer := Start;`, failed with an access check, since constants
  were evaluated before all variables. Such a constant is now evaluated where it
  is declared, and passed by reference like a variable.
* A call of a procedure without parameters through an access value that is
  declared in an enclosing subprogram raised `Constraint_Error`: no room was kept
  for the empty list of parameters.
* `P'Access` for a subprogram that uses variables of its package failed when it was
  called, since the value did not refer to the package.
* A formal object of an anonymous access-to-subprogram type stopped the compiler.
* `X'Old` in a postcondition was missing. Pre- and postconditions given on a body
  without a separate declaration were ignored.
* A handler for `Ada.Assertions.Assertion_Error` did not get the exception that a
  failed assertion raises.
* A package that is a library unit could not use a deferred constant of a
  private type as the default of a parameter, or a private type in an anonymous
  access-to-subprogram parameter, and an instance of `Ada.Containers.Vectors`
  could not be a library unit. The declarations are now put in order for these
  too (`Put_Types_First`).
* `"a" & "b"` failed if an array of arrays of controlled records was visible,
  since the string was tried as an aggregate of those (C433A04).
* `X'Size` for an array ignored a `Component_Size` given for its type (CD30010).
* `<` was accepted for records.
* A name made visible by two identical import clauses was "ambiguous" with
  itself (`psc-symbols.adb`, `Lookup_In_Import_Clauses`).
* A loop over `Boolean` never ended: `".."` in `A2X.Core.Boolean` called itself.
* An `array (Idx) of T` could hang, because a local constant that names another
  constant was followed for ever (`Value_Of_Local_Constant`).
* A conversion from a real to a fixed-point type reinterpreted the bits.
* Division by zero of two universal integers raised `Program_Error`.
* A child unit parsed before its parent failed with "Enclosing module not
  found". Units are now ordered parents first.

* An operator as actual parameter of an instance always meant the predefined one,
  unless it was relational; a library-level instance with a predefined operator
  as actual caused an internal error.
* `function "+" (L, R : P.T) return P.T renames P."+";` was rejected if `T` is a
  derived type or another one with predefined operators, and a renaming of a
  relational operator under its own name called itself for ever. The same
  recursion happened with `P."<" (L, R)` in the body of a user-defined `"<"`.
* `P."-" (X)` was not found if any user-defined `"-"` was visible.
* A renaming of `"&"`, or of a logical operator for arrays, failed when called
  with an access check, and `"**"` could not be renamed or be an actual
  parameter. `X ** N` was rejected if a `"**"` had been declared somewhere.
* A type conversion `P.T (X)` was rejected if `P` also has a type derived from a
  user-declared one (`Is_Inherited_Operation`).
* `A < B` was ambiguous in an instance with a formal `"<"`, if the actual type and
  its `"<"` are declared in a package within a subprogram.
* An enumeration literal of a private part could not be the actual parameter of an
  instance nested in the same package. A character literal was looked up where
  the formal type is declared, not the actual one.
* `subtype S is T range L .. F` in an instance stopped code generation if the
  actual for `L` or `F` is a constant like `ASCII.DEL` (C35507P). The value of a
  constant can be a reference to another module's constant; it is followed now.
* Two subprograms with the same types in an instance: the body was matched with
  the wrong declaration (A83009B).

## Bugs found and not fixed

These are in the shared semantics or run time. Those marked * were reproduced
with the `.a2x` dialect too.

* `Check_Import_Clauses` in `psc-trees-semantics-static.adb` (about line 2617) always
  looks at clause 1, not clause `I`, so only the first missing `with` of a unit
  is reported. Found by reading.
* In the dialect, a child package that reads a variable of its parent fails at
  run time with an access check (`psc-interpreter.adb:12112`). Fixed for strict
  Ada.
* \* In the dialect: `array (1 .. 3) of T` cannot be indexed by an `Integer`,
  aggregates need `[...]`, and `T'Range` of an array object is not resolved.
  Strict units handle all three.
* An exception in a parallel thread is reported, but the program goes on and
  can still print "PASSED".
* Checks that are not made yet are listed in `subtype_bounds.md`.
* A type's parameters are evaluated before constants that need a library call,
  such as a bound `Integer'Last`, are finished. A check inside such a bound can
  fail wrongly unless it is left out at compile time.
* A variable without an initial value holds null, and arithmetic on it
  raises an exception. Ada allows that, but does not require it.
* The message for an unhandled exception gives its full A2X name
  (`A2X.Core.Exceptions.Constraint_Error`).
* `-(2 ** 63)` as the bound of an integer type overflows at run time.
* Rare race: evaluating a library constant at startup, an exception can
  escape and the program then hangs (Ada202x `case_stmt`, once; not repeated
  in 594 runs). Run suites with a time limit.
* Aggregates: bounds taken from the choices, null ranges, and the order and
  number of evaluations are wrong (most of C432).
* When searching a directory, a file with syntax errors is reported if its name
  matches any name used in the program, even a local variable's.

* An array object in a declare expression of a generic unit, whose component type
  is a formal private type, and whose aggregate calls a formal function that
  returns that type: `(declare A : constant array (1 .. N) of Element :=
  (others => Make (N)); begin ...)`. The instance fails with "stack overflow",
  which is really a bad address, if the actual type is a record. A block
  statement works, and so does calling the function first. The type of the array
  has the same name in the template and in the instance, and types that are
  parameters of other types are sometimes compared by name (`Equiv_Tree`).

## The ACATS

* **Only 4.2 is run since 2026-12-26** (decision of the user), since 2.6 is
  redundant with it. The 2.6 figures in the tables above are final.
* 2.6 is in `../ACATS_26`; 4.2 was downloaded from ada-auth.org on 2026-12-25
  to `../ACATS_42`. GCC's copy has no B tests, so it is not a substitute.
* The first 7 characters of a file name are the test name. The main program is
  in the `.AM` file, or in the file whose procedure has the file's name.
  Files `F...` in SUPPORT are foundations.
* The runner uses the `Report` of the suite, unmodified (`REPSPEC.ADA` and
  `REPBODY.ADA`, or `REPORT.A` and `VERSION.A`). Ours is now in
  `testsuite/ACATS/support`, only for our own regression tests, since it does
  not print the time.
* The trace the runner writes follows guide section 6.2.1, but has not been
  given to the grading tools.

## Tools

* On macOS, do not copy a new build over an executable that is running: every
  later start of that file is killed. Use a new directory for each test run.
* Load on the machine makes tasking tests time out. Rerun a lost test by itself
  before blaming a change.
* ayacc: source lines up to 260 characters, lexemes up to 80. aflex needs `-i`
  to ignore case, and `ENTER` for start states.
* ayacc copies action code into a package body, so helper subprograms go after
  the second `%%`, before `##%procedure_parse`.
* **Run all five suites before calling shared run-time or semantics code done.**
  The strict-Ada tests alone missed two changes that only ParaSail showed.
  Compare failures with a build of the previous commit, not with memory: 10
  ParaSail and 23 Ada202x tests already failed before phase 5.
* `Find_Source_Pos` stores its result in the tree, so calling it can change what
  the reflection library reports.
* GNAT 15 crashes on the generated strict parser, `ada_strict_recovery.adb` and
  `ada_strict_subunits.adb` with `-gnatN`, so
  `build/compiled_a2x_main_with_interp.gpr` leaves that switch out. That project
  did not list `ada_parser/` at all until phase 5, so `make` failed from phase 1
  on.
* `testsuite/support/runtests.sh` asks before replacing an old `runtests.out`;
  without a terminal it cancels and runs nothing. Move the file away first.
* The programs that `gnatmake` starts need `realpath` on macOS, or the script
  that stands for the assembler waits forever.

Rules that the ACATS seems not to test are listed in `acats_gaps.md`.

Error recovery, spelling, and the tests in `testsuite/Ada2Y` have their own
notes: `ada_error_recovery_notes.md`. The plan for shared instances of generic
units is `ada_generic_sharing_plan.md`.

Compiling strict Ada with LLVM has its own notes: `ada_compiler_plan.md` and
`ada_compiler_fixes.md`. An array can have at most 65,533 elements, the limit of
`Basic_Array`; a larger one raises `Constraint_Error`.
