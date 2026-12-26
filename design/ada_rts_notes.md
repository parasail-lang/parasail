# Notes: Ada run-time library and ACATS work

What was learned while carrying out `ada_rts_plan.md`. Newest facts replace
older ones; numbers have dates.

## Where things stand (2026-12-25)

Phases 0 to 4 are done.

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
| 4.2 | 1 | 2600 | 52 | 1698 | 691 | 142 | 6 | 11 |
| 4.2 | 2 | 2600 | 184 | 1698 | 448 | 129 | 114 | 27 |
| 4.2 | 3 | 2600 | 341 | 1413 | 629 | 135 | 60 | 22 |
| 4.2 | 4 | 2600 | 686 | 1117 | 463 | 154 | 102 | 78 |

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

So phase 4, the core library, is what blocks the most tests that parse in full.
The table of "Not yet supported" above predates phase 3, which added `use` of a
local package.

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
* Known looseness: T'Base is T; the subtype in a discrete range
  `T range A .. B` is dropped except in loops and array indexes; defaults of
  formal subprograms are ignored; most pragmas are ignored; `goto` labels are
  parsed and dropped. B tests (which must be rejected) have not been tried.

## Package Standard and strict units

* A strict unit is marked by the import `Standard.*`, which the parser adds.
  `Symbols.Is_Strict_Ada_Region` tests for it, so the dialect is unaffected.
* **Lookup.** A strict unit sees its own scopes, then `use` clauses, then
  `Standard`, and nothing else. The dialect sees its imports, `A2X.Core` and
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
* **Private types** are transparent: after the package specification the full
  type is used everywhere (`Complete_Private_Types`), so breaking privacy is
  not detected. Strict types are never `Is_Limited`.
* **`use`**: all packages used are searched, and overloads are combined.
  `Num_Visible` ends the visible part of a region.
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
* `Calendar.Time` is a number of nanoseconds since the start of 2150, which
  covers the years 1901 to 2399 in 64 bits.
* Tests that need more than one program run, such as CE2108E and CE2108F,
  fail because the runner gives each test an empty directory.

## Running programs

`-run` is a synonym of `-command`. With nothing after it, the last library-level
procedure without parameters in the last `.adb` file is run. If there is none
the exit status is 2. Bare `-command` used to fall into the interactive prompt.

## Bugs found and fixed

* A name made visible by two identical import clauses was "ambiguous" with
  itself (`psc-symbols.adb`, `Lookup_In_Import_Clauses`).
* A loop over `Boolean` never ended: `".."` in `A2X.Core.Boolean` called itself.
* An `array (Idx) of T` could hang, because a local constant that names another
  constant was followed for ever (`Value_Of_Local_Constant`).
* A conversion from a real to a fixed-point type reinterpreted the bits.
* Division by zero of two universal integers raised `Program_Error`.
* A child unit parsed before its parent failed with "Enclosing module not
  found". Units are now ordered parents first.

## Bugs found and not fixed

These are in the shared semantics or run time. Those marked * were reproduced
with the `.a2x` dialect too.

* `Check_Import_Clauses` in `psc-trees-semantics-static.adb` (about line 2617) always
  looks at clause 1, not clause `I`, so only the first missing `with` of a unit
  is reported. Found by reading.
* \* A child package that reads a variable of its parent fails at run time with
  an access check (`psc-interpreter.adb:12112`).
* \* In the dialect: `array (1 .. 3) of T` cannot be indexed by an `Integer`,
  aggregates need `[...]`, and `T'Range` of an array object is not resolved.
  Strict units handle all three.
* A long chain of `and`/`or` over unresolved operands takes exponential time
  (C43106A when `Report` is missing). C87B07D may be the same.
* After an unhandled exception some programs never exit (C24003A, C24106A,
  C24203A, C2A002A: "Null value not allowed here", then a timeout).
* An exception in a parallel thread is reported, but the program goes on and
  can still print "PASSED".
* Checks that are not made yet are listed in `subtype_bounds.md`.
* A type's parameters are evaluated before constants that need a library call,
  such as a bound `Integer'Last`, are finished. A check inside such a bound can
  fail wrongly unless it is left out at compile time.
* `for J in 0 .. Age'(17)` as the range of a type is not resolved.
* A function that ends without `return` does not raise `Program_Error`.
* A variable without an initial value holds null, and arithmetic on it
  raises an exception. Ada allows that, but does not require it.
* The message for an unhandled exception gives its full A2X name
  (`A2X.Core.Exceptions.Constraint_Error`).
* An `out` argument whose subtype is narrower than that of the parameter is
  not checked after the call (CE3704C and others).
* The user's own `"="` is ignored.
* `-(2 ** 63)` as the bound of an integer type overflows at run time.
* `Float'Image (2.5)` is ` 2.5`, not ` 2.50000000000000E+00`.
* A discriminated private type is not supported.
* Rare race: evaluating a library constant at startup, an exception can
  escape and the program then hangs (Ada202x `case_stmt`, once; not repeated
  in 594 runs). Run suites with a time limit.
* Aggregates: bounds taken from the choices, null ranges, and the order and
  number of evaluations are wrong (most of C432).
* `A * B` for two fixed-point types is unresolved, and results
  are not model numbers.
* `T'First` of a generic formal type, `T'Size` and `T'Address` are missing.
* Statements in a package body fail in code generation when they use another
  library unit (C23006B, C83031E, `psc-trees-semantics-dynamic.adb:4266`).
* When searching a directory, a file with syntax errors is reported if its name
  matches any name used in the program, even a local variable's.

## The ACATS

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

* ayacc: source lines up to 260 characters, lexemes up to 80. aflex needs `-i`
  to ignore case, and `ENTER` for start states.
* ayacc copies action code into a package body, so helper subprograms go after
  the second `%%`, before `##%procedure_parse`.
* `testsuite/support/runtests.sh` asks before replacing an old `runtests.out`;
  without a terminal it cancels and runs nothing. Move the file away first.
