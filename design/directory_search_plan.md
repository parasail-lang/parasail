# Plan: one main file plus a directory search, instead of listing every source file

Status: draft for review. Step 0 is done (commit f3d32be), the driver now
sets the exit status (see "Exit status" under Step 0), and Step 0b is done.
Steps 1-4 are not started.

## Goal

Today every interpreter (`parasail_main`, `ada202x_main`, `sparkel_main`,
`javallel_main`, `parython_main`, and the `_gtk` variants) must be given every
source file on the command line, standard library first:

    a2xi ../aaa.a2i helper.a2x annotation_ok.a2x -command Test_Annotations_Ok

The goal is to give only the main file and let the tool find everything else:

    a2xi annotation_ok.a2x -command Test_Annotations_Ok
    a2xi -I ../common -I ~/mylib annotation_ok.a2x -command Test_Annotations_Ok

That means:

* a `-I <directory>` flag, which can be repeated, and an implicit
  `-I <directory of main file>` that is always searched first;
* parsing the files in the search directories (each language has known
  suffixes) to learn which units each file defines;
* analyzing only the units the main program actually needs.

The work is in steps 0 to 4, plus Step 0b. Step 0 (merging `Parse_All` and
`Analyze_And_Interpret_All`) is a refactor you asked for, it changes no
behavior, and it lands as its own commit before any search work starts.
Step 0b (Ada-style default imports for the Ada-like languages) is a language
change that also makes Step 3 simpler for those languages.

---

## Step 0: merge into `PSC.Syntax.Parse_Analyze_And_Interpret_All`

### How it works now

* `PSC.Syntax.Parse_All (Total_Errors, Command_Given, Parsers)`
  (`semantics/psc-syntax.adb`) reads the command line. It handles the flags,
  parses each file, and, oddly, when it reaches `-command` it also *runs
  semantic analysis and the command* (`PSC.Trees.Semantics.Analyze (Command)`)
  from inside the argument loop.
* Then `PSC.Trees.Semantics.Analyze_And_Interpret_All (Total_Errors,
  Command_Given)` (`semantics/psc-trees-semantics.adb`) has to work out what
  already happened:
  * with no `-command`, it analyzes and enters the interactive
    "Command to execute:" loop;
  * with `-command`, it does nothing, because that work was already done;
  * on errors, it starts and then shuts down the thread servers so the
    library-level `Server_Creator` task can end.
* Each main program calls the two in sequence and passes `Total_Errors` and
  `Command_Given` between them. Nothing else uses those values.

### The change

1. Add `procedure Parse_Analyze_And_Interpret_All (Parsers : Parser_Array);`
   to `PSC.Syntax`, replacing `Parse_All`. `Total_Errors` and `Command_Given`
   become local variables.
2. Restructure the body into three clear stages:
   1. **Scan arguments and parse.** This is the existing loop with one change:
      when it sees `-command`, it saves the command words and ends the loop,
      without analyzing. Flags stay positional (`-lang` still picks the parser
      for the files that follow it).
   2. **Analyze and run**, only if there were no syntax errors:
      `Analyze (Command)` when a command was given, otherwise print
      "Beginning semantic analysis" and call `Analyze`.
   3. **Shut down on errors**, using the existing
      `Start_Up_Thread_Servers` / `Shut_Down_Thread_Servers` sequence and the
      existing "Internal error: Unhandled exception" handler, both moved from
      `Analyze_And_Interpret_All`.
3. Remove `Analyze_And_Interpret_All` from `psc-trees-semantics.ads/.adb`.
   `Analyze`, `Start_Up_Thread_Servers` and `Shut_Down_Thread_Servers` are
   already public, so `PSC.Syntax` can call them directly.
4. Change each main program to make one call:
   `parser/parasail_main.adb`, `parser/parasail_main_gtk.adb`,
   `ada202x_parser/ada202x_main.adb`, `sparkel_parser/sparkel_main.adb`,
   `javallel_parser/javallel_main.adb`, `parython_parser/parython_main.adb`,
   `parython_parser/parython_main_gtk.adb`.
   Also check `parser/compiled_main_with_interp.adb` and
   `ada202x_parser/compiled_a2x_main_with_interp.adb`; a grep shows they do not
   call either routine today.
5. Keep the interactive "Enter input files:" mode (used when there are no
   arguments) working the same way.

**Behavior to keep exactly:** the messages printed and their order, the error
counts, and the fact that `-command` must come last. One small difference: a
syntax error now always stops analysis before `-command` runs. Today the
command runs only if `Total_Errors = 0` at that point, so in practice this is
the same.

**Exit status (done, after Step 0).** Before this change, compile-time
errors already gave status 1, through `Shut_Down_Thread_Servers`, but
run-time errors and a `-command` naming an unknown routine gave 0. The driver
now sets the status at the end, using constants declared in `PSC.Syntax`:

| Status | Constant | Meaning |
|--------|----------|---------|
| 0 | `Exit_Success` | No errors. A status the program set itself (the `Set_Exit_Status` builtin) is kept. |
| 1 | `Exit_Compile_Time_Errors` | Syntax or semantic errors. Also what GNAT gives for an unhandled internal exception. |
| 2 | `Exit_Usage_Errors` | Bad flag or flag argument, input file that cannot be opened, or a `-command` whose routine is not found or gets the wrong number of arguments. |
| 3 | `Exit_Run_Time_Errors` | Failed assertion or run-time check, exception raised in execution, or termination by the user. |

When more than one applies, the first in this order wins: flag/file usage
errors, compile-time errors, `-command` usage errors, run-time errors.
Run-time errors are counted in `PSC.Messages.Put_Message` (any message kind
other than `Info` or `Warning`) once `Analyze_Library` is about to execute
commands. `-command` usage errors are counted in
`PSC.Trees.Semantics.Num_Command_Errors`. The test harness ignores exit
status, so no expected outputs change.

**Verification:** `make`, then `testsuite/support/runalltests.sh` (all five
languages), and `runtests.sh -c` for the ParaSail compiler path. Results must
be identical to before.

---

## Step 0b: Ada-style default imports for the Ada-like languages

### How it works now

A stand-alone module or operation with no `import` (no `with`, in the
Ada-like syntax) gets a default import list from `Default_Import_Clauses`
(`psc-trees-semantics-static.adb`). The default is `import *` for a top-level
unit, or `import A::*` for a child unit `A::B`. A bare `*` matches every
library unit, so a top-level unit with no `import` can use any user unit
without naming it. This is a deliberate "friendlier" rule for ParaSail.
Standard Ada does not allow it: a unit sees only what its context clause
names, plus `Standard` and its own ancestors.

Separately, `Init_Standard_Imports` (`psc-symbols.adb`) gives every unit
visibility on `<stdlib>::Core::*` and `<stdlib>::Containers::*`, plus
`Standard::*` for the Ada-like languages. The standard library prefix is
`PSL` for ParaSail and Parython, `A2X` for Ada202x, `SSL` for Sparkel, and
`java` for Javallel. That part is not changing.

### The change

For `Languages.Ada_Ish` (Ada202x and Sparkel; Decisions, item 6), the
default import list becomes the unit's **own full name**, instead of `*` or
`A::*`:

* It must not be empty. An empty `Import_Clauses` is how the code recognizes
  a symbol that is *not* stand-alone: see `Apply_Import_Filter` and
  `Innermost_Import_Clauses` in `psc-symbols.adb`.
* Import matching is by prefix (`Symbol_Included_In_Import`), so
  `import A::B` covers `A::B` itself and its ancestors `A`, and no other
  unit. That is exactly Ada's implicit visibility. Ancestors are also
  visible already through the enclosing-region rule in `Apply_Import_Filter`.
* The same prefix rule gives Ada's meaning for an explicit `with A.B`: `A`
  becomes visible too, but sibling `A.C` does not.
* ParaSail, Parython and Javallel keep the current `*` / `A::*` default.

`Default_Import_Clauses` is called in two places, for modules (around line
2966) and for operations (around line 3665). Both choose by language, or the
function itself takes the language into account.

**Package bodies (done).** In Ada, the spec's context clause also applies
to its body. A body gets its own symbol in the first pass, linked to the spec
through `Other_Part` and `Completion_Of`, with its own `Import_Clauses` taken
only from its own context clause. So for the Ada-like languages, the first
pass now gives a stand-alone body the spec's import clauses followed by its
own. It builds a new list, because `Lists.Append` of one list to another
shares nodes. This never came up for ParaSail, because the default there,
`*`, already covers everything.

The Ada202x grammar does not accept a stand-alone subprogram *spec* at
library level, so subprograms have no separate spec whose context clause
would need to carry over.

**Child units.** `with A2X.Test;` makes package `A2X.Test` visible, but not
the separate child unit `A2X.Test.Test_Boolean`. That needs
`with A2X.Test.Test_Boolean;`, as in Ada.

**Context clauses within a file (done).** `Add_Top_Level_Tree` used to keep
the most recent non-empty context clause (`Current_Import_Clauses`) and apply
it to later units in the same file that had none. For the Ada-like languages,
a context clause now applies only to the unit that follows it, as in Ada.
The other languages keep the carry-over. No test or example needed a change
for this.

### Impact

Both Ada-like standard libraries compile unchanged. These needed `with`
clauses, which is what Ada requires too:

* **Ada202x tests:** `core_boolean` (`with A2X.Test.Test_Boolean`),
  `para_block` (`with First_Delay_Expired`), `simple_fib`
  (`with Simple_Fib`).
* **Sparkel tests:** `core_boolean` (`with SSL.Test.Test_Boolean`),
  `drinking_phils`, `for_loop`, `n_queens`, `qsort`, `simple_fib`, and
  `sort_regr_tests` (both its own file and its copy of `qsort.skl`). In
  `for_loop`'s expected output, a warning's line number moved from 45 to 46.
* **`ada202x_examples`:** `n_queens`, the three `n_queens_sync` variants,
  `qsort` and `word_count`. All of them now compile with no errors and give
  the same results as before. (The n_queens solutions come out in a
  different order, because the search runs in parallel, but the set of
  solutions is the same.)

In nearly every case, one unit used another unit declared in the same file.
Ada requires a `with` even then, because each compilation unit stands alone.
The `-command` fallback that looks routines up in `<stdlib>::Test` does not go
through the import filter, so it is unaffected.

**Found along the way, already there before this change:** calling an
unresolved name such as `A2X.Test.Test_Boolean` after `with A2X.Test;`
causes `Error: Internal: raised CONSTRAINT_ERROR ... tag check failed` in
`Create_Call_Interps`, while it reports the error. The run still stops with
the right semantic errors.

### Effect on Step 3

For the Ada-like languages, a unit's context clause, its ancestors and its
spec/body pairing then name every user unit it can depend on. The standard
library is always loaded in full. So Step 3 rule 2 (collecting names from
the tree) is not needed for Ada-like units, and their needed set can be
worked out exactly.

**Verification:** after adding the `with` clauses, the full suite for all
five languages, plus all `ada202x_examples`, must give the same results as
before.

---

## Step 1: `-I` flags and the search path

* New flags `-I <dir>` and `-I<dir>`, repeatable, order significant. They are
  recorded in a `Search_Dirs` vector in `PSC.Syntax`, or in a small new
  package, for example `PSC.Source_Search`.
* The directories of all files named on the command line go at the front of
  `Search_Dirs`, in command-line order, except the directory of an
  explicitly named standard library file (Decisions, item 5). A file named on the command line counts as an **explicit
  file**, exactly as today.
* Directories are not searched recursively, as with GNAT's `-I`. A recursive
  form could be added later if it is wanted.
* Directories are listed with `Ada.Directories.Search`, keeping only files
  whose suffix belongs to one of the parsers in `Parsers`. The listing is
  sorted by name so results do not depend on the file system.
* `Parser_Operations` gets the suffixes each parser accepts:

  | Language | Interface | Body/other |
  |----------|-----------|------------|
  | ParaSail | `.psi`    | `.psl`     |
  | Ada202x  | `.a2i`    | `.a2x`     |
  | Sparkel  | `.ski`    | `.skl`     |
  | Javallel | `.jli`    | `.jll`     |
  | Parython | `.pri`    | `.pry`     |

  For explicit files, the parser comes from `-lang`, as today. For files found
  by search, it comes from the suffix, and `Set_Language` is called whenever
  it changes. `Analyze_Library` already restores the last parsed language.
* **Standard library.** Decided (Decisions, item 1): `<install>/lib/aaa.<ext>`
  is loaded first, unless an `aaa.*` file is named on the command line.

---

## Step 2: separate parsing from adding units to the library

At the moment, `Add_Top_Level_Tree` (`psc-trees-semantics.adb`), called from
the grammars, appends each tree straight to `Library` (an interface or
standalone operation declaration) or `Library_Bodies` (everything else).
Everything parsed gets analyzed.

### The change

1. Add a **unit table**. For each top-level tree it records:
   * the tree;
   * its full name (from `Module.Tree.Name` or the operation's name);
   * its kind: interface, body, standalone operation declaration, or
     standalone operation definition;
   * the source file and directory index;
   * whether it came from an explicit file;
   * its language;
   * a "needed" flag.

   `Add_Top_Level_Tree` adds to this table instead of the library lists. The
   import-clause handling (`Current_Import_Clauses`) does not change.
2. Add a **selection step** before `Analyze_Library` (Step 3) that moves the
   needed units, in a fixed order, into `Library` and `Library_Bodies`. With no
   search directories and only explicit files, every unit is needed and the
   order is today's, so this step is safe to land and test on its own.
3. **Parsing search files quietly.** A file found by search is parsed with
   echo and listing off and with its messages buffered. That means adding a
   capture mode to `PSC.Messages` (begin capture, end capture, replay or
   discard), because the parsers report errors straight through
   `Put_Message`. Its syntax errors are reported only if
   * one of its units turns out to be needed, or
   * a needed name is still unresolved at the end. In that case the error
     says "File X had syntax errors and may define Y".

   That way the existing test directories, which contain files with
   deliberate errors (for example the `errors.err` cases), do not break just
   because they are on the search path.
4. **Check that parsing has no other side effects.** Before relying on the
   selection step, confirm that the parsers (ParaSail, Ada202x, Sparkel,
   Javallel, Parython) do nothing beyond building trees, calling
   `String_Lookup`, and calling `Add_Top_Level_Tree`. In particular: no
   symbol-table entries, no counters that tag trees in a way that assumes they
   will be analyzed, and no listing file opened when a search file is parsed.
5. **Parse lazily.** Search directories are parsed only if, after the
   explicit files, the needed set (Step 3) has names that no unit defines.
   Existing command lines, which already list everything, then do no extra
   work and produce exactly the same output.

---

## Step 3: work out which units are needed

The starting set is every unit in an explicit file, including the standard
library. Next, keep adding units to the needed set until nothing new is
added. These are the rules for what a needed unit U pulls in.

1. **Import and `with` clauses.** `import A::B` (ParaSail) or `with A.B`
   (Ada-like) pulls in unit `A::B`. `import A::B::*` pulls in every unit whose
   name starts with `A::B::`.
2. **Names referenced in U, filtered by what U can see.** A stand-alone
   module or operation never has an empty import list once the first pass
   has seen it. If it has no `import`, `Default_Import_Clauses` gives it one
   (`psc-trees-semantics-static.adb`, around line 2966 for modules and
   line 3665 for operations): `import *` for a top-level unit, or
   `import A::*` for a child unit `A::B`. `*` matches every library unit at
   any depth (`Symbol_Included_In_Import` in `psc-symbols.adb`). So a
   top-level unit with no `import` can refer to any unit in the library, and
   its import list says nothing about which ones it uses.

   So walk U's tree once with `PSC.Trees.Visitor` and collect every
   identifier and qualified-name component. A unit whose last name component
   matches one of them is pulled in only if U could see it, by the same rules
   `Apply_Import_Filter` uses:
   * it matches one of U's import clauses, explicit or default;
   * it matches one of the standard imports (`PSL::Core::*` and
     `PSL::Containers::*`, plus `Standard::*` for the Ada-like languages);
   * or it encloses U.

   This rule is needed only for ParaSail, Parython and Javallel. After
   Step 0b, an Ada-like unit's dependencies on user units are all named in
   its context clause, so rules 1, 3 and 4 cover them.

   For a unit with explicit imports, or a child unit with the default
   `A::*`, this filter keeps out most unrelated units. For a top-level unit
   with the default `import *`, it lets every matching name through. That
   still pulls in more than strictly needed (Decisions, item 2): the cost is
   extra analysis time, plus possibly an extra unit when a local name matches
   a library unit's name. Missing a needed unit would cause a semantic error
   instead, which is worse.

   Two implementation notes:
   * The default import list is attached to the *symbol* during the first
     pass. The tree's own `Import_Clauses`, set by `Add_Top_Level_Tree` at
     parse time, is still empty when there is no `import`. The closure
     calculation runs before the first pass, so it must supply the same
     default itself, ideally by calling `Default_Import_Clauses` instead of
     copying its rule.
   * In `Apply_Import_Filter`, the `Is_Empty (Sym.Import_Clauses)` test is on
     the symbol being looked up, not on the unit doing the lookup. Because
     stand-alone items always get a non-empty list, an empty list there means
     "not a stand-alone item", so the test is the stand-alone check that the
     comment there describes, not just defensive coding.
3. **Parents.** `A::B::C` pulls in `A::B` and `A`, whichever of them exist as
   units.
4. **Interface and body.** A needed interface pulls in its body (the class or
   package body with the same full name), and the reverse. A standalone
   operation declaration pulls in its definition.
5. **The `-command` operation.** It already lives in the main file, so it is
   in the starting set. If it is given qualified (for example
   `Pkg::Op`), its prefix is added as a name to resolve.

**Resolving a name to a unit.**
* Units from explicit files come first.
* Otherwise, the first directory in `Search_Dirs` order that defines the name
  wins.
* If two files in the *same* directory both define a needed name, that is an
  error that names both files.
* A shadowed definition in a later directory produces a warning only with
  `-debug`.

**Order passed to analysis.** First the explicit files' units in command-line
order, as today, then units found by search in the order they were found.
Because `First_Pass_List` enters all names before `Second_Pass_List` runs,
order should not matter. Step 4 tests that directly, with a main file that
depends on a searched-for unit.

**Unresolved names.** Most collected identifiers are local names, so a
leftover name is not an error by itself. It is reported only if semantic
analysis later fails on it, which it does already. The only extra message is
the one from Step 2.3 about a file with syntax errors that might have
defined the name.

---

## Step 4: tests, scripts and documentation

* **New tests** in `testsuite/ParaSail` and `testsuite/Ada202x`:
  * main file plus helper in the same directory, with no helper on the
    command line;
  * helper in another directory, reached with `-I`;
  * an unneeded file with syntax errors in the directory, which must be
    ignored;
  * a needed file with syntax errors, which must be reported;
  * the same unit defined in two directories, where the first wins;
  * the same unit defined twice in one directory, which is an error;
  * an interface in one file and its body in another, both found by search;
  * a child unit `A::B` pulling in parent `A`.
* Run the **full suite** after each step: all languages, interpreter, and the
  `-c` compiler path.
* **`pslc.csh` / `interp.csh`:** unchanged at first. They still pass explicit
  file lists, which keeps working. They could later rely on the default
  standard library instead of naming it.
* **Documentation:** the usage message (if any), `CLAUDE.md` build/run notes,
  and the reference manuals' command-line sections.

---

## Decisions (all open questions settled)

1. **Standard library location.** Use `<install>/lib/aaa.<ext>`, where
   `<install>` is the parent of the directory holding the executable and
   `<ext>` is the interface suffix of the driver's main language (`psi`,
   `a2i`, `ski`, `jli`, `pri`). `make local-install` copies all five
   `aaa.*` files into `install/lib`. The standard library is parsed first,
   before any other file, and only if no file named `aaa.<ext>` (for any of
   the driver's languages) is given on the command line. That way existing
   scripts and tests, which name it explicitly, still load it only once.
   Interactive mode (no arguments) is unchanged.
2. **Pulling in units that are not imported.** Yes for ParaSail, Parython
   and Javallel (Step 3, rule 2). No for Ada202x and Sparkel, whose context
   clauses name every user unit they depend on (Step 0b).
3. **Exit status.** Non-zero, with values 1-3 (see Step 0).
4. **Recursive search.** No, not for now.
5. **Directories searched.** Always the directories of all files named on
   the command line, in command-line order, and then the `-I` directories in
   order. The one exception is the directory of an explicitly named
   standard library file. For `interp.csh` that is `lib/`, which also holds
   the ParaSail compiler, and parsing it on every run would be slow.
6. **Ada-style default (Step 0b).** Ada202x and Sparkel (`Languages.Ada_Ish`).

## Commits

1. Step 0, the merged entry point. No behavior change. (Done: f3d32be.)
   Then the exit status. (Done: d507faf.)
2. Step 0b: the Ada-style default, together with the `with` clauses it
   requires in the tests and examples. (Done.)
3. Step 2.1–2.2, the unit table and selection step, with every unit selected.
   No behavior change. (Done: 3f5ffe1.)
4. The standard library from `<install>/lib` (decision 1), and
   `local-install` copying every language's `aaa.*` there. (Done: af1af7c.)
5. Steps 1, 2.3–2.5 and 3: `-I`, quiet lazy parsing, and the needed-unit
   calculation, with the new tests `ParaSail/dir_search` and
   `Ada202x/dir_search`. (Done.)
6. The rest of Step 4: scripts and documentation.

## As built

Where the implementation differs from, or settles details left open by,
the steps above:

* **Laziness.** For ParaSail, Parython and Javallel, any identifier might
  name a unit (rule 2), so there is no way to tell that every needed name
  has been found; every search directory is parsed. For Ada202x and
  Sparkel, the search stops after the first directory at which every `with`
  clause of a needed unit names a unit exactly. A command line that names
  only the standard library has no directory to search.
* **Hiding** is by full name and kind (interface-like or body): a unit
  from an explicit file hides every searched unit with the same name and
  kind, and a searched unit hides those in later directories. Names are
  compared without regard to case, in every language.
* **Duplicates.** A needed module (interface, or body) defined in two files
  of one directory is an error. Operations are not checked, as they may be
  overloaded.
* **Syntax errors in searched files** are reported (and counted) if a unit
  of the file is needed, or if the file's name (less its suffix, and for
  a child unit such as `a-b.a2i` or `a.b.a2i`, the part after the last `-`
  or `.`) is used as an identifier in a needed unit, since a syntax error
  may have stopped the file from defining the unit it was meant to. They
  are not reported just because some `with` clause names no unit: that
  would block analysis, which gives the better message.
* **Output.** Without `-command`, each needed searched file is shown as
  "Parsing <file> (found by search)". Files found by search, and the
  standard library found by default, get no `.lst` listing file, and the
  code generator no longer tries to append to a missing one.
* **Code.** `PSC.Trees.Semantics.Library_Units` holds the unit table and
  the needed-unit calculation; identifiers are recorded through a hook in
  `PSC.Trees.Identifier.Make` while parsing. `PSC.Messages` has a capture
  mode for parsing quietly. The search itself is `Search_Directories` in
  `PSC.Syntax`.
