# Plan: making the Ada2X interpreter usable as a regular Ada implementation

Status: 2026-12-26: phases 0 to 6 are done. All decisions are
recorded under "Decisions". Results, and what was learned, are in
[ada_rts_notes.md](ada_rts_notes.md). "What works today" describes the state
before phase 0.

## Goal

User code is ordinary Ada: it refers to `Standard` (implicitly), `Ada.*`,
`System.*`, `Interfaces.*` and its own packages, never to `A2X.*`. The
interpreter uses `A2X.*` only behind the scenes, to desugar type
declarations. ACATS tests, through a `Report` package, measure progress.

## Summary

1. **The parser is the first obstacle to ACATS, ahead of `Report`.** Of 2454
   executable ACATS 2.6 source files, 22 parse today. A trial `Report` using
   `Univ_String` already compiles and prints PASSED, so `Report` can land
   early, but almost no ACATS test can reach it yet.
2. **Add a strict Ada parser for `.ads`/`.adb`** beside the current one, and
   leave the indentation-sensitive `.a2x`/`.a2i` dialect alone.
3. **Put `Standard` at the end of `aaa.a2i`.** The visibility hook for it
   already exists, but it needs a precedence rule: today a `Standard.Boolean`
   is ambiguous with `A2X.Core.Boolean`.
4. **Subtype constraints and run-time checks are a large piece of work.**
   Today a constraint on a named type is recorded and then ignored, a failed
   check does not reach a handler, and assigning past the end of an array
   silently extends it. ACATS depends on all three.
5. Then grow `lib/ada_rts`, starting with `Ada.Text_IO`, `System` and
   `Ada.Containers.Vectors`.

---

## What works today

Found by running small programs and the ACATS sources through
`install/bin/a2xi`, on copies outside the repository.

### Parsing the ACATS (A, C, CX, CZ and E tests)

| Input | Files with no syntax errors |
|-------|-----------------------------|
| As distributed | 22 of 2454 |
| Everything but literals and comments lowercased | 198 of 2454 |

Reserved words are recognized only in lower case and identifiers are case
sensitive, so case is the first problem. With case out of the way, the first
error in the other 2256 files is mostly one of these:

* **Plain layout.** The lexer produces `INDENT`, `OUTDENT` and `NEWLINE`
  tokens and the grammar requires them. Each of these fails: a statement on
  the same line as `then`; `procedure T is begin null; end T;`; a one-line
  record; code with no indentation; a nested `begin ... end` block.
* **Small gaps:** `use` in a declarative part (the largest single cause),
  `end;` with no name, the `begin` part of a package body, `use type`,
  incomplete types, formal `(<>)`, `delta`/`digits` with `range`,
  `new T'(...)`, package renaming, stand-alone subprogram specs, `goto`.
* **Large features:** tasks, protected types, subunits, `tagged`, variant
  parts, representation clauses.

This counts only the *first* error in each file, so later ones are hidden.

### Semantics and run time

| Probe | Result |
|-------|--------|
| Trial `Report` with `Univ_String`; `Test`, `Ident_Int`, `Result` | Works, prints PASSED |
| Package-body state, simple generic package, explicit `raise` and handler | Works |
| `package Standard` in user code | Directly visible with no `with`; `Standard.X` works too |
| `Standard` declaring `Integer` or `Boolean` | "Ambiguous definitions", including inside `aaa.a2i` |
| String literal for an array type extended with `"from_univ"` | Accepted, so a real `String` is feasible |
| Constrained array object, `Str (5 .. 9)` | "NYI: Type_Conversion" |
| Character literals as enumeration literals | Not resolved |
| Overflow and divide by zero, with `when others` | Handler not reached; the host exception ends the program |
| `X := 12` where `X` is in `1 .. 10`, for a subtype, or a new type `range 1 .. 10` | No check |
| Passing 77 to a parameter of `subtype S is Integer range 1 .. 10` | No check |
| `S'First`, `S'Last` | The bounds of `Integer`, not 1 and 10 |
| `X in S` | "construct is ambiguous" |
| `subtype Even ... with Predicate => ...` | Accepted, never checked |
| `A (A'Last + 2) := 5` | The array grows |
| Raising any exception | Prints pages of thread and object dumps |
| Child unit found by search before its parent | "Enclosing module not found" |

### Which tests to aim for first

By a rough text search, 1291 of the 2454 files `with` nothing but `Report`,
and 821 use none of: tasks, protected types, generics, tagged types, access
types, representation clauses, subunits, `goto`, variants, discriminants,
fixed, float, renaming, unchecked programming. Those 821 are the first target.
457 files mention `Constraint_Error`.

---

## Design

### 1. A strict Ada parser

New `ada_parser/` with its own lexer and grammar, derived from
`ada202x.y`, building the same `PSC.Trees`:

* free-form layout: no `INDENT`, `OUTDENT` or `NEWLINE` tokens;
* reserved words in any case;
* identifiers folded to the spelling first seen. `aaa.a2i` is parsed first,
  so `PUT_LINE` becomes its `Put_Line`, and messages keep readable names;
* no dialect extensions (`#name` literals, `==`, optional semicolons).

It is chosen by suffix: `.ads`, `.adb`, and ACATS's `.ada`, `.a`, `.am`,
`.dep`. The driver already takes several parsers, but `Parser_For` allows one
interface and one body suffix per *language*. That becomes a suffix list per
parser, compared without regard to case.

A unit parsed this way is marked **strict**, which also selects the rules in
the sections on `Standard`, constraints and exceptions. `.a2x` units keep
today's rules, so existing tests and examples do not change.

**Friendlier behavior, later.** Two features of the dialect are worth offering
in strict Ada without returning to a layout-sensitive grammar:

* *Missing semicolons:* error productions report the missing `;` and carry
  on, so that one slip gives one message and the rest is still checked.
* *Indentation:* an optional mode warns or complains about unreasonable
  indentation. It is a separate check that compares the starting columns of
  matching constructs, using positions the lexer records on every token. The
  grammar never sees layout. The lexer should record these from the start.

**Retiring the dialect, later.** Once the strict parser handles what they use,
convert the `.a2x` tests, the examples and finally `aaa.a2i` to strict Ada,
then remove `ada202x.y`. `aaa.a2i` goes last. It uses operators Ada does not
have (`"=?"`, `"from_univ"`, `"[..]"`, `"indexing"`), `#name` literals and
attribute-named functions, so it needs either Ada aspects in their place or a
library-only mode of the strict parser. New files are written in strict Ada
from phase 1 on.

*Alternative considered:* relaxing the current grammar. The layout tokens run
through nearly every compound construct, and the dialect relies on both
layout and lower-case-only reserved words (`aaa.a2i` has a component named
`Mod`). Each fix would risk the existing tests. The cost of a second grammar
is that some desugaring code is duplicated, so shared tree-building helpers
move from the `.y` file into an Ada package first.

### 2. Package Standard

At the end of `lib/aaa.a2i`, as `package Standard`. That exact name is what
`Init_Standard_Imports` already looks for and what `Standard.Integer`
requires, so `A2X.Standard` or `A2X.Core.Standard` would need renaming logic
for no gain.

* **Contents (RM A.1):** `Boolean`, `Integer`, `Natural`, `Positive`,
  `Long_Integer`, `Float`, `Long_Float`, `Character`, `Wide_Character`,
  `Wide_Wide_Character`, `String`, `Wide_String`, `Wide_Wide_String`,
  `Duration`, and the four predefined exceptions. `Storage_Error` is not in
  `A2X.Core.Exceptions` yet.
* **Lookup, strict units:** own scopes, then `Standard`, then `use` clauses.
  `A2X.*` is not visible unless named in a `with`, which only run-time
  library units should do.
* **Lookup, `A2X.*` units:** they do not see `Standard`. This removes the
  ambiguity errors. Dialect units outside `A2X.*` prefer `A2X.Core` over
  `Standard`, so they behave as now.
* **Integer types.** The engine represents every object in 64 bits, with some
  values reserved for null, large-object pointers, universal integers and
  short strings. So `Integer` and `Long_Integer` have the same range and
  representation, which Ada permits. They are still *distinct types*:
  `Long_Integer` is a new type, not a subtype, so that overloading and
  required conversions work. (`Long_Long_Integer` was added later, the same way.)
  With no `Short_Integer`,
  the ACATS tests for it are legitimately not applicable.
* **Implicit references:** the grammar makes plain identifiers such as
  `Integers` and `Array_Types`. Strict units use full `A2X.Core.*` names,
  marked compiler-generated so that they bypass visibility and a user's own
  `Integers` cannot capture them.
* **Strings:** `String` is a real array type. A string literal is allowed for
  *any* array of a character type, so the front end does the conversion
  rather than each type declaring `"from_univ"`. `S'Image` in strict units
  returns `String`, not `Univ_String`.
* **Characters:** 'x' must also work as an enumeration literal. `Character`
  itself stays a wrapper of `Univ_Character` limited to 256 values.
  `ada202x_examples/standard.a2x` is the starting point for these packages.

### 3. Subtype constraints

**What exists.** For a constraint or predicate on a type declaration, the front
end appends the annotation to `Constraint_Annotations` of the type's
`Type_Semantic_Info` and makes a region holding the "current instance". Two
types that differ only in constraints are kept distinct, sharing
`U_Base_Type`. The only consumer is that comparison: `Annotation_Action` in
`psc-trees-semantics-dynamic.adb` generates no code for an annotation that
belongs to a declaration. ParaSail behaves the same way. An annotation written
directly on a parameter, `X : Integer {X in 1..10}`, *is* checked, through
`Check_Nested_Block_Op`; one on a named type is not.

**What to add:**

* **Distinguish the kinds.** Range, index and discriminant constraints raise
  `Constraint_Error`. Predicates raise `Assertion_Error` and depend on the
  assertion policy. The grammar currently turns `range L .. H` into a plain
  annotation, so it must mark it as a range.
* **Evaluate bounds once,** when the subtype is elaborated, as Ada requires,
  and store them with the subtype. A re-evaluated expression would give wrong
  answers if a variable in it later changed.
* **Use the bounds:** `S'First`, `S'Last`, `S'Range`, `X in S`, `for I in S`,
  case coverage, and array index subtypes. This part is useful before any
  check is.
* **Check at each conversion to the subtype:** initialization, assignment, `in`
  parameters and `out` copy-back, results, components, qualified expressions,
  type conversions, and generic formal objects.
* **New types too.** `type N is range 1 .. 10` is an instance of `Integers`
  whose range is ignored after arithmetic. Its first subtype should carry the
  constraint and its base type should not, so that an intermediate result may
  exceed the range, as in Ada.
* **Array index constraints.** `Str (5 .. 9)` now gives "NYI". Assigning to a
  constrained array checks lengths and slides.
* **A dedicated range-check instruction,** taking a value and two bounds,
  rather than a nested block for each check. Omit it when the source subtype
  is statically within the target. General predicates can use the existing
  nested block.
  Phase 3 used a library operation per type instead of an instruction; see
  [subtype_bounds.md](subtype_bounds.md).

**Scope.** The representation and code generation are shared, so ParaSail could
use them too. Checking is on for strict units only at first. Turning it on for
ParaSail could make existing programs fail, so that is a separate decision.
The idea in `properties.a2x`, subtypes as objects of a `T'Properties` type, is
one way to store the bounds. Phase 2 chose hidden constants instead; see
[subtype_bounds.md](subtype_bounds.md).

### 4. Exceptions

* Map failures detected by the interpreter to occurrences delivered to the
  innermost handler: overflow, division, range, index, length and null access
  to `Constraint_Error`; failed assertions to `Assertion_Error`.
* Automatic array growth stays for the dialect only.
* Print the dumps made while raising only under a `-debug` flag. An unhandled
  exception prints one line, as other Ada compilers do, and exits with 3.

This work is in shared interpreter code, so all five languages are retested.

### 5. Library layout and lookup

```
lib/aaa.a2i          A2X.* needed for desugaring, then package Standard
lib/ada_rts/         Ada.*, System.*, Interfaces.*  (.ads / .adb)
testsuite/ACATS/support/   our Report, for regression tests only
testsuite/ACATS/     runner, and the list of tests expected to pass
```

* File names follow GNAT's default for user units: `ada-text_io.ads`.
* `<install>/lib/ada_rts` is searched automatically, after the user's
  directories and `-I`. `testsuite/ACATS/support` needs an explicit
  `-I`; the ACATS runner uses the units of the suite itself.
  `make local-install` copies `lib/ada_rts`.
* **Find files by name first.** The search now parses every file in a
  directory. For a strict `with Ada.Text_IO`, try `ada-text_io.ads` and
  `.adb`, then fall back to parsing the directory. Otherwise every run would
  parse the whole run-time library.
* Analyze parents before children, whatever order they were found in.
* RTS bodies may use `A2X.*` and imported built-ins.
* **Running a main program.** These are equivalent when `main.adb` holds
  procedure `Main`:

      a2xi main.adb -run
      a2xi main.adb -command
      a2xi main.adb -command Main

  * `-run` means the same as `-command` everywhere, arguments included, and
    must also come last.
  * With no arguments, the main procedure is the library-level procedure
    without parameters in the last `.adb` file named on the command line. If
    that file has more than one, it is the last, as in ACATS files that put the
    main procedure after the units it uses.
  * If there is none, that is a usage error (exit status 2).
  * With neither flag, the interpreter prompts for commands, as now. A bare
    `-command` also does that today, so no working use of it changes.

### 6. What leaves `aaa.a2i`

| Now | Becomes |
|-----|---------|
| `A2X.Core.Vectors`, `Containers.Arrays`, `Keys`, `Key_Value` | Implementation of `Ada.Containers.*` |
| `Core.IO` | `Ada.Text_IO` |
| `Core.Time`, `Core.Clock` | `Ada.Calendar`, `Ada.Real_Time`; `delay` needs a small core part |
| `Core.Random` | `Ada.Numerics.Discrete_Random`, `Float_Random` |
| `Core.Atomic` | `System.Atomic_Operations.*` |
| `Core.Closed_Intervals`, `A2X.Test.*` (about 430 lines) | A test-support file |

Everything the grammar or the rest of the core uses stays: `Integers`,
`Modulars`, `Floats`, `Fixeds`, `Enums`, `Array_Types`, the access types,
`Basic_Arrays`, `Countable_Ranges`, `Intervals`, `Indexables`, the `Univ_*`
types, `Exceptions`. Nothing is moved until its replacement works and the
tests and examples that use it have been updated; `Vectors` and `Arrays` are
used in many of them.

### 7. Which ACATS

* **2.6 (Ada 95)**, already on this machine, for the first steps.
* **4.2 (Ada 2012)** as soon as tests are running. The user's guide gives 4188
  tests in 4963 files. The C, A, CX, CZ and E directories hold about 2780 files,
  against 2454 in 2.6, so most of the work carries over. The site has no suite
  for Ada 2022 yet.
* **How to get it.** The CVS site serves files one at a time. The ACATS page also
  offers the whole suite as `ACATS42.ZIP` (about 11 MB), with later changes
  collected in a "Modified Test File" (currently 4.2A). Those are quicker, and
  give a known version. The CVS site is then for looking at single files and
  their history, and for tests newer than the last modification list.
* **Grading.** 4.2 includes grading tools (`GRADE.A`, `SUMMARY.A`) that read an
  *event trace*, a CSV file of compile and run events, and compare it with a
  summary of what each test expects. For B tests this includes checking the line
  of every error. Our runner writes this format from phase 0. We build the
  tools with GNAT, and they replace most of our own classification. `REPORT.A`
  can write the run-time events itself. The guide expects the summary tool to
  work on older versions too.

---

## Phases

Each phase ends with the existing suites for all five languages showing no
new failures, and with ACATS counts recorded.

**Phase 0: measurement (done).** Write the ACATS runner in `testsuite/ACATS`. It
takes the location of the ACATS from a variable (the tests are not copied into
the repository), runs tests in parallel with a time limit, writes event traces,
and reports each test as syntax error, semantic error, crash, failed, not
applicable or passed. It fails only if a test on the expected-pass list
regresses. Also add `Report` version 0, the trial version, using `Univ_String`.
Take the parse counts for both 2.6 and 4.2, so that the parser is designed
against the newer suite from the start.
*Done when:* the runner reproduces the counts above for 2.6.

**Phase 1: strict parser (done).** Lexer, layout-free grammar and the small gaps.
Large features are parsed in full but reported as "not yet supported", so that
one unsupported construct gives one clear message. Fix parent-before-child
ordering here too, since multi-file tests need it. Add `-run`, and the default
main procedure for `.adb` files.
*Done when:* nearly all of the 2454 files parse, and none of the 821 simple
ones has a syntax error.

**Phase 2: Standard, strings and characters (done).** Package `Standard`, the lookup
rules, constrained and unconstrained arrays, slices, string literals. Also the
first part of section 3: subtypes that know their bounds, with correct
attributes and membership, since `Positive` and `String` need them. `Report`
switches to `String` with the official spec, which is what lets tests run.
*Done when:* the first ACATS tests pass and are on the expected-pass list.

**Phase 3: exceptions, then constraint checks (done).** Section 4 first, so that a
failed check can be caught, then the checks in section 3. Work through chapters
2 to 6 of the 821 simple tests, most common failure first. Move the
expected-pass list to ACATS 4.2 during this phase.
*Done when:* most of those tests pass, from the 4.2 suite.

**Phase 4: core run-time library (done).** `ada_rts` lookup by file name, then:
`Ada`, `System`, `Ada.IO_Exceptions`, `Ada.Exceptions`, `Ada.Text_IO` (with
`Integer_IO`, `Enumeration_IO` and so on), `Ada.Calendar`,
`Ada.Characters.Handling` and `Latin_1`, and the Ada 83 names `Text_IO` and
`Calendar` as library-level renamings. (Generic units and local packages, from
phase 5, had to come first; `Ada.Sequential_IO` and `Ada.Direct_IO` were added.)
File input and output can use built-ins
that already exist in `psc-interpreter-io.adb` but that `aaa.a2i` does not
declare. `ada202x_examples/ada_bigtests` has an older `Ada.Text_IO` to draw on.
*Done when:* the unmodified ACATS `Report` (2.6 has `REPSPEC.ADA` and
`REPBODY.ADA`; 4.2 has `REPORT.A`) compiles and works, and replaces ours.

**Phase 5: generics, tagged types and containers (done).** Fix the known problems
with nested generic instances, then tagged types, `Ada.Finalization`,
user-defined indexing and iteration, and `Ada.Containers.Vectors`, followed by
the ordered and hashed containers. `Ada.Strings.*` and `Ada.Numerics.*` also go
here. Move packages out of `aaa.a2i` as each replacement lands. (Nothing has been
moved yet: all but `Containers.Arrays` and `Closed_Intervals` are used by the
dialect's own tests or examples. They can go when those are converted to strict
Ada.)
*Done when:* a set of typical user programs, chosen in advance, runs both here
and under GNAT with the same output.

**Phase 6: the rest of the language (done).** Tasks and protected
types (mapped to host tasks, not to the existing concurrent objects; see the
notes), subunits, variants,
representation clauses, streams, `Interfaces.*`. Then the B tests, which check
that illegal programs are rejected and need precise error positions. Order by
how many ACATS tests each one unblocks.

**Next:** analyzing generic units that are not instantiated, which most of the
BC tests need, and sharing instances (see
[ada_generic_sharing_plan.md](ada_generic_sharing_plan.md)); bounded containers; legality
rules for representation clauses. The notes list the known gaps.

**Later, in any order:** missing-semicolon recovery, the indentation check, and
converting `.a2x` files to strict Ada.

---

## Risks

* **Shared semantics code.** `Ada_Ish` includes Sparkel. New behavior is
  conditional on the strict flag, not on `Ada_Ish`.
* **Hidden errors.** Parsing more files will expose semantic failures not
  visible now. The size of phase 3 is the least certain part of this plan,
  more so now that it includes subtype constraints.
* **Null as "uninitialized".** The engine reserves a value for null, so
  `Integer'First` is `-2**63+1`, and reading an uninitialized variable
  stops the program. ACATS may exercise both.
* **Speed.** Checks add instructions. A trivial program now takes about
  0.17 s, which suits running thousands of tests; watch it as `Standard` and
  the run-time library grow. Constraint checks are the largest new cost.

## Decisions

1. **Strict parser:** decided. A separate lexer and parser for `.ads`/`.adb`,
   with `.a2x` files converted to it eventually. Missing-semicolon recovery and
   an indentation mode come later.
2. **Integer size:** decided. `Integer` and `Long_Integer` both use the
   engine's 64-bit representation. Subtype constraints must be enforced.
3. **ACATS version:** decided. Start with 2.6 and move to the newest, 4.2,
   soon.
4. **File names:** decided. Full names, such as `ada-text_io.ads`, not GNAT's
   shortened run-time form.
5. **Running a main program:** decided. `-command` is still required, but with
   nothing after it, it runs the main procedure of the named `.adb` file.
   `-run` is a synonym. See section 5 of the design. This may be relaxed later
   if users find the flag annoying.
