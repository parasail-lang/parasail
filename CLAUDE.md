# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Overview

ParaSail is a pointer-free, pervasively-parallel programming language and compiler/interpreter system. The repository also contains related language variants: Ada202x, Sparkel, Javallel, and Parython. The entire implementation is written in Ada 2012/2022 using GNAT.

## Build Commands

**Prerequisites**: `gnat`, `gprbuild`, `tcsh/csh`, `libreadline-dev`

```bash
# Build everything (ParaSail + all language variants + docs + local install)
make

# Build only ParaSail interpreter
make build

# Build a specific language variant
make build_ada202x
make build_sparkel
make build_javallel
make build_parython

# Optimized build (default is debug with -O0)
make DEBUG=off

# Build with OpenMP parallelism
make OMP=on

# Install to local install/ directory
make local-install

# Build documentation PDFs
make doc
```

Individual language builds use `gprbuild` directly against `.gpr` files in `build/`:
```bash
gprbuild -p -g -O0 -gnato -gnata -gnatE -P build/parasail
```

## Running Programs

```bash
psli main.psl -I ../lib_dir -command main
```

- The standard library `<install>/lib/aaa.<ext>` (for example `aaa.psi` or
  `aaa.a2i`) is parsed first, unless an `aaa.<ext>` file is named on the
  command line. `<install>` is the parent of the executable's directory.
- Only the main file need be named. The other units it needs are found by
  searching (not recursively) the directories of the files named on the
  command line, then each `-I dir` (or `-Idir`) in order. Ada202x and
  Sparkel find units through `with` clauses; ParaSail, Parython and
  Javallel also through any identifier naming a visible unit.
  See `design/directory_search_plan.md`.
- `-all-errors` reports every semantic error in strict Ada, even those that are
  probably due to an unknown name that was reported already.
- `-no-aspect-warnings` turns off the warnings for aspects in strict Ada that are not
  known or have no effect. The table is in `semantics/psc-ada_aspects.adb`: change it when
  an aspect is implemented.
- `-require-status LEVEL` makes it an error to use, in strict Ada, a feature of an Ada Issue whose
  status is below LEVEL (`proto`, `arg`, `ada2y` or `ada22`; the default is `proto`), and
  `-allow-status LEVEL` turns off the warnings for those that have at least this status.
  `-all-ai-uses` reports every use, not only the first of each AI. The table is in
  `semantics/psc-ada_issues.adb`; `build/make_ada_issues.py` refreshes it from the ARG's web site.
  See `design/ada_issue_status_plan.md`.
- `-assertions check|ignore` sets the `Assertion_Policy` that holds where no pragma gives one;
  the default is `check` for the interpreter, and `ignore` for `a2xc.csh`, unless `-A` is given.
  Units of the library always check theirs.
- `-share none|library|all|report` says which instances of generic units in strict
  Ada call one shared copy of the body, if that is possible; the default is
  `none`. `report` is `all` with a list. `A2XI_SHARE` in the environment sets the
  default, to run a test suite both ways. See `design/ada_generic_sharing_plan.md`.
- `-run` executes the main procedure of the last `.adb` file named, and
  `-command P` executes `P`. The flags of the interpreter come before these; what follows
  them belongs to the program: the parameters of `P`, if it has any, and
  the arguments that `Ada.Command_Line` returns. If no `.adb` file is named, `-run`
  means the same as `-command`.
- `a2xi` parses `.ads` and `.adb` files (and `.ada .a .am .au .dep`, if named
  on the command line) with the strict Ada parser in `ada_parser/`: layout has
  no meaning and case does not matter. `.a2i` and `.a2x` files use the
  indentation-sensitive dialect in `ada202x_parser/`.
- `-fold-case` makes names first seen in strict Ada lower case. `bin/a2xc.csh`
  uses it, so that names in object files do not depend on the user's capitals.
- In strict Ada, a `with` clause for a unit that is not found is an error, and so
  is a `use` clause for a package without a `with` clause.
- Exit status: 0 success, 1 compile-time errors, 2 usage errors (bad flag,
  missing file, unknown `-command` operation), 3 run-time errors.

## Running Tests

Tests require `install/bin` on your PATH:
```bash
export PATH="$PWD/install/bin:$PATH"

# Run all tests for all languages
cd testsuite && ./support/runalltests.sh

# Run all ParaSail tests
cd testsuite/ParaSail && ../support/runtests.sh

# Run specific tests
cd testsuite/ParaSail && ../support/runtests.sh clock for_website

# Run with compiler (not interpreter)
cd testsuite/ParaSail && ../support/runtests.sh -c

# Run a single test with compiler
cd testsuite/ParaSail && ../support/runtests.sh -c apply_op
```

Test output diffs are written to `./runtests.out`. To update expected output after a valid change:
```bash
cp tmp/tmp.out apply_op/test.out
```

Each test in `testsuite/ParaSail/<testname>/` contains `test.sh` (execution script) and optionally `test.out` (expected output).

`python3 testsuite/check_platform.py` builds and tests everything in a copy of the
sources, `<root>-check`, and writes `report.txt` there. It is meant for trying
another machine, such as one with Linux; `-h` lists its options.

## Compiling Strict Ada

`bin/a2xc.csh` runs the LLVM-generating compiler (`lib/compiler.psl`) on strict
Ada; `-h` lists the options. It needs LLVM's `llc` on the PATH.
```bash
bin/a2xc.csh -O2 -b3                 # once: compile the libraries and the compiler
bin/a2xc.csh -O2 -o prog main.adb    # compile and link a program
python3 testsuite/Ada2Y/compiled.py  # compare compiled code with the interpreter
python3 testsuite/Ada2Y/compiled.py -n 20  # the same, each program 20 times
python3 testsuite/Ada2Y/descriptors.py  # check that files agree on type descriptors
```
Redo `-b3` after changing `lib/aaa.*` or `lib/ada_rts`. After changing a type in
`psc-interpreter.ads` that is streamed, or how it is streamed, the old compiler
program is of no use: `make build_ada202x DEBUG=off`, then `bin/a2xc.csh -i -O2 -b3`. The
same holds after changing the components of a type in the sources of the compiler
(`lib/compiler.ps?`, `lib/llvm_printer.ps?`). Compiled code finalizes objects as the
interpreter does, also after exceptions (`design/ada_exceptions_and_finalization.md`).
Library packages are elaborated by the compiler (`-compiling`), so the statements of
a package body cannot call an entry of a library-level task in compiled code.
See `design/ada_compiler_plan.md`.

## Architecture

### Compilation Pipeline

```
Source (.psl/.psi/.a2x/etc.)
    → Parser (YACC/Flex in parser/ or *_parser/)
    → AST (PSC.Trees hierarchy)
    → Semantic Analysis (semantics/)
    → PSVM Code Generation (semantics/)
    → PSVM Interpreter (interpreter/)
```

### Key Directories

| Directory | Purpose |
|-----------|---------|
| `parser/` | ParaSail lexer/YACC grammar and main entry point |
| `parser/gen/` | Auto-generated Ada from YACC/Flex (do not edit manually) |
| `semantics/` | Type system, name resolution, semantic analysis, PSVM code generation (~75K lines) |
| `interpreter/` | ParaSail Virtual Machine (PSVM) instruction set and execution engine (~32K lines) |
| `lib/` | Standard library written in ParaSail/PSI |
| `lib/ada_rts/` | Run-time library for strict Ada units (`Ada.Text_IO`, `Ada.Containers.*` and so on), found by file name. `build/make_wide_strings.py` generates the units for wide strings; run it after changing those for `String`. `build/make_stable_containers.py` generates the nested packages `Stable` in the containers, and `build/make_bounded_containers.py` the bounded containers from the unbounded ones; run both, in this order, after changing those |
| `build/` | GNAT project files (`.gpr`) and build configuration |
| `testsuite/` | Regression tests organized by language (ParaSail, Ada202x, Sparkel, etc.) |
| `ada202x_parser/`, `sparkel_parser/`, `javallel_parser/`, `parython_parser/` | Language-variant parsers |
| `ada_parser/` | Strict Ada parser (`.ads`, `.adb`), part of the Ada202x interpreter |
| `testsuite/Ada2Y/` | Tests of strict Ada, by topic; correct programs print the same as with GNAT. `mutate.py` measures error recovery |
| `ada_examples/` | Example programs in strict Ada, and `errors/` with deliberate mistakes |
| `testsuite/ACATS/` | Runner for the Ada conformity tests (see its README) |
| `design/` | Architecture design documents describing the execution model |
| `documentation/` | Reference manuals, PDFs, white papers |
| `share/tools/` | Editor integrations (vim, emacs), vi tags scripts |

### Core Ada Packages

- **`PSC.Trees`** (`semantics/psc-trees.ads`) — Root AST node hierarchy for all language constructs
- **`PSC.Interpreter`** (`interpreter/psc-interpreter.ads`) — PSVM instruction set (variant record), storage regions, type descriptors, execution engine
- **`PSC.Interpreter.Builtins`** (`interpreter/psc-interpreter-builtins.adb`) — Built-in I/O, math, container, and string operations (~119K lines)
- **`PSC.Trees.Semantics.Static`** — Type checking and name resolution
- **`PSC.Trees.Semantics.Dynamic`** — PSVM code generation

### Entry Points

Each language has its own main program:
- `parser/parasail_main.adb` → ParaSail interpreter
- `ada202x_parser/ada202x_main.adb` → Ada202x interpreter
- Similar pattern for Sparkel, Javallel, Parython

### GNAT Project Structure

`build/shared.gpr` holds common compiler/linker settings. Language-specific `.gpr` files reference it and specify their `Source_Dirs` spanning `parser/`, `parser/gen/`, `semantics/`, and `interpreter/`.

### Language Variants

All variants (Ada202x, Sparkel, Javallel, Parython) share the same `semantics/` and `interpreter/` packages but have their own parsers in separate `*_parser/` directories. The `lib/` directory contains the standard library in ParaSail syntax (`.psl`/`.psi` files).

## CI

GitHub Actions (`.github/workflows/parasail-make-all.yml`) runs `make` on every push to `main` on `ubuntu-latest`.
