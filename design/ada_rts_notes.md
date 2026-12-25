# Notes: Ada run-time library and ACATS work

What was learned while carrying out `ada_rts_plan.md`. Newest facts replace
older ones; numbers have dates.

## Where things stand (2026-12-25)

Phases 0 to 2 are done.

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
| 4.2 | 1 | 2600 | 52 | 1698 | 691 | 142 | 6 | 11 |
| 4.2 | 2 | 2600 | 184 | 1698 | 448 | 129 | 114 | 27 |

No test that passed after phase 1 was lost. The passing tests are in
`testsuite/ACATS/expected_pass_26.txt` and `expected_pass_42.txt`. The rise in
"Failed" is tests that used not to compile.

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

First semantic error or crash after phase 2, by number of 2.6 tests:

| Tests | Message | Needs |
|---|---|---|
| 93 | Type `FILE_TYPE` is not visible | the I/O packages |
| ~35 | `Ada`, `System`, `Text_IO`, `Time` or `Address` is not visible | library units |
| 21 | operand not resolved | several causes; see "Bugs" |
| 19 | operation not resolved | `T'Size`, formal types |
| 14 | Type `Short_Integer` is not visible | not applicable tests |
| 13 | construct is ambiguous | fixed-point `*` and `/` |

Of the 108 tests that now run and report a failure, many need
`Constraint_Error` from a check, which is phase 3. The most valuable
parser-level gap is still `use` of a locally declared package.

## How the strict parser works

* `ada_parser/ada_strict_lex.l`, `ada_strict.y`; build with
  `make -C ada_parser/build`, then gprbuild. 466 rules (ayacc's limit is 1000),
  11 shift/reduce conflicts, all correctly resolved by shifting, and no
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

## Running programs

`-run` is a synonym of `-command`. With nothing after it, the last library-level
procedure without parameters in the last `.adb` file is run. If there is none
the exit status is 2. Bare `-command` used to fall into the interactive prompt.

## Bugs found and fixed

* A name made visible by two identical import clauses was "ambiguous" with
  itself (`psc-symbols.adb`, `Lookup_In_Import_Clauses`).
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
* No range, index or length check is made yet, so tests of
  `Constraint_Error` fail.
* `use` of a package declared locally is not supported.
* `and`, `or`, `xor`, `not` and `<` on arrays are missing.
* `A * B` for two fixed-point types is ambiguous or unresolved, and results
  are not model numbers.
* `T'First` of a generic formal type, `T'Size` and `T'Address` are missing.
* Assignment to a slice of a slice is rejected (C52103C).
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
* `Report` (`lib/acats`) has the official spec, with `String`. `Time_Stamp`
  returns "TIME NOT AVAILABLE" until there is a clock.
* The trace the runner writes follows guide section 6.2.1, but has not been
  given to the grading tools.

## Tools

* ayacc: source lines up to 260 characters, lexemes up to 80. aflex needs `-i`
  to ignore case, and `ENTER` for start states.
* ayacc copies action code into a package body, so helper subprograms go after
  the second `%%`, before `##%procedure_parse`.
* `testsuite/support/runtests.sh` asks before replacing an old `runtests.out`;
  without a terminal it cancels and runs nothing. Move the file away first.
