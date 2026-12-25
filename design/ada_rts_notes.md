# Notes: Ada run-time library and ACATS work

What was learned while carrying out `ada_rts_plan.md`. Newest facts replace
older ones; numbers have dates.

## Where things stand (2026-12-25)

Phases 0 and 1 are done.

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

| Suite | Tests | Passed | Pending | Semantic error | Crash | Failed | Other |
|-------|-------|--------|---------|----------------|-------|--------|-------|
| 2.6 | 2333 | 51 | 1521 | 621 | 125 | 6 | 9 |
| 4.2 | 2600 | 52 | 1698 | 691 | 142 | 6 | 11 |

Two complete runs of 2.6 gave the same 51 passes. The passing tests are in
`testsuite/ACATS/expected_pass_26.txt` and `expected_pass_42.txt`.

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

First semantic error or crash, by number of tests:

| Tests | Message | Needs |
|---|---|---|
| 91 | Type `FILE_TYPE` is not visible | `Ada.Text_IO` and the other I/O packages |
| 78 | "NYI: Type_Conversion" | constrained arrays, conversions |
| 51 | Imported item not found | missing library units |
| 42 | "Hiding of X not permitted" | Ada's hiding rules in strict units |
| ~200 | `Character`, `String`, `Float`, `Natural`, `Constraint_Error`, ... | `Standard` |

So Phase 2 (`Standard`, strings) is the right next step, and local `use` is
the most valuable parser-level gap.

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
* \* `array (1 .. 3) of T` cannot be indexed by an `Integer`: the anonymous
  range is a different type. `array (Integer range 1 .. 3)` compiles, but
  indexing it in a loop fails an overflow check in `"indexing"`.
* \* Array aggregates need `[...]`; `(1, 2, 3)` is rejected.
* \* `T'Range` of an array object is not resolved.
* \* An unresolved `Integer'Image (...)` fails an assertion
  (`psc-trees-semantics-static.adb:16101`).
* A long chain of `and`/`or` over unresolved operands takes exponential time
  (C43106A when `Report` is missing). C87B07D may be the same.
* After an unhandled exception some programs never exit (C24003A, C24106A,
  C24203A, C2A002A: "Null value not allowed here", then a timeout).
* `Integer'Image (9)` has no leading space.

## The ACATS

* 2.6 is in `../ACATS_26`; 4.2 was downloaded from ada-auth.org on 2026-12-25
  to `../ACATS_42`. GCC's copy has no B tests, so it is not a substitute.
* The first 7 characters of a file name are the test name. The main program is
  in the `.AM` file, or in the file whose procedure has the file's name.
  Files `F...` in SUPPORT are foundations.
* `Report` version 0 (`lib/acats`) uses `Univ_String`, and lacks the wide
  versions, `Legal_File_Name` and `Time_Stamp`. The official spec needs
  `Standard.String`.
* The trace the runner writes follows guide section 6.2.1, but has not been
  given to the grading tools.

## Tools

* ayacc: source lines up to 260 characters, lexemes up to 80. aflex needs `-i`
  to ignore case, and `ENTER` for start states.
* ayacc copies action code into a package body, so helper subprograms go after
  the second `%%`, before `##%procedure_parse`.
* `testsuite/support/runtests.sh` asks before replacing an old `runtests.out`;
  without a terminal it cancels and runs nothing. Move the file away first.
