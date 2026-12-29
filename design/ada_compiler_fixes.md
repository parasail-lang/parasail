# Fixes made while planning the compiler for strict Ada

December 2026.  The plan itself is `design/ada_compiler_plan.md`.  When this
work started, `bin/a2xc.csh` was for the `.a2i` dialect, the libraries did not
link, and no strict Ada program could be compiled.

"Also interpreted" marks fixes that change what the interpreter does.

## 1. Front end

| Problem | Fix |
|---|---|
| Also interpreted: `with ada.streams;` or `ada.finalization` in lower case gave errors in the library, or `Finalize` was silently not called.  The spelling of a name is the first one seen, and the front end compares with, or builds, `Ada`, `Finalize`, `A2X_Put_Bytes` and others. | `Note_Attribute_Spellings` (`psc-syntax.adb`) notes them all in advance.  89 programs behave the same in lower case. |
| Names in object files depended on the user's capitals, so files did not link (`Ada.text_io.Put_Line`). | New flag `-fold-case`: names first seen in strict Ada are lower case.  Used by `a2xc.csh`. |
| Types and operations declared in overloaded subprograms had the same full name. | `Name_And_Index` (`psc-symbols`) adds `#2`, `#3`.  Tests `overloaded_blocks`, `overloaded_types`. |
| Also interpreted: operations of a record type in a local package lacked the parameters of imported operations. | `Type_Decl_Action` (`psc-trees-semantics-dynamic.adb`) visits just the imported operations.  Test `local_package`. |
| An operand that was moved shared its register with the null left behind. | It has its own register for the null. |
| `import A::*` made every unit of `A` needed. | It just makes them visible (`library_units.adb`). |
| The optimized front end crashed in `Make_Select` (GNAT 15 finalizes the reference of a renamed vector element wrongly). | Copies instead of renamings (`ada_strict.y`). |

## 2. Run-time and interpreter

| Problem | Fix |
|---|---|
| About 70 builtins could not be called from compiled code. | `pragma Export` for each. |
| Also interpreted: every operation on a string looked up three type names in a hash table if one of the types did not exist. | It looks again only once there are more types (`psc-univ_strings.adb`).  The compiler became 1.6 times faster on `word_count.adb`. |
| Also interpreted: for Ada the name of the array type for long strings had `SSL`, so it was never found, and long strings stayed in the string table forever. | `A2X` (`psc-languages.adb`).  A program has the type only if something uses that instance, so the old behavior is still the common one. |
| Descriptors contained raw pointers (`Interface_Views`, trees), so output differed from run to run and crashed when read. | They are written by contents, or left out. |
| "Type descriptor for X is missing" was a crash. | It is a message, and the compiler now emits the types found within values (`Find_Types_In_Object`). |
| An operation without a routine crashed the writing of descriptors. | Index 0, name 0. |
| Checks were off in compiled programs, since only the front end turned them on. | `_psc_set_strict_ada_checks`, called by the main program. |
| Failures in run-time routines ended a compiled program. | They become Ada exceptions: `Raise_Failure_In_Program`, one way for the interpreter and compiled code.  Unhandled ones give exit status 3. |
| A handler in compiled code read the wrong up-level variables. | It is called with its own static link. |
| Class-wide views lost the tag; converting to an interface failed. | Interpreter and compiled code now share the routine (`Select_Ancestor_Of_Poly_Obj`, `Create_Poly_Obj_Exported`). |
| A failed conversion `T'Class (X)` gave a null that compiled code did not recognize, so there was no exception. | `Unwrapped_Polymorphic_Value` returns the null of the type. |
| Objects of wrapper types were created wrongly. | `Create_Object_Exported` unwraps the type first. |
| Operations nested in a type of a subprogram did not find the frame. | `Record_Enclosing_Frame`, `Enclosing_Frame_Or_Type`. |
| They found that of another task, or one that was gone after a recursive call. | `PSC.Interpreter.Elaborations`, for the interpreter as well. |
| Rarely, "Large object has null region chunk" in programs with many threads. | The range of valid addresses was extended without a lock, and counted the last chunk in words, not bytes; `Address_Bounds`. |
| A compiled routine called by the run-time could have at most 5 parameters. | `Call_With_Many` in `Call_Compiled_Routine`; now 61. |

## 3. The compiler (`lib/compiler.ps?`, `lib/reflection.ps?`)

- Overflow, division by zero, index, null and assertion checks raise the Ada
  exceptions (`Emit_Int_Op`, `Emit_Ada_Check`, `Raise_If_Ada`).
- An unsigned `/=` used the LLVM operation `div`, which does not exist; `udiv`.
- Code of an instance of a library-level generic was not emitted by any file.
  `Decl_Compile_Pos` says where the instance is, which decides the file.
- Endless recursion through regions, which ended in a stack overflow.
- A package that is only renamed in a subprogram was compiled again within it,
  which gave duplicate definitions.  Recognized by its full name.
- Objects are put on the stack only if they are large and not a wrapper.
- A store of an operation descriptor without a destination, calls of nested
  operations through a type, inlining of nested routines, homonyms.
- New options `--main=NAME`, `--main-file=FILE`, `--closure=FILE`,
  `--exclude=DIR/`.

- A constant that is only a copy of another one, such as a formal object whose
  actual is `ASCII.NUL`, was named in the object file as it is written
  (`_ASCII.NUL`), and nothing defines that symbol, so linking failed.  It now
  has the full name of the original, `_Standard.ASCII.NUL`
  (`Name_Of_Selected_Const` in `psc-trees-semantics-dynamic.adb`).  This
  applies to strict Ada and package Standard only.

## 4. Building

- `bin/a2xc.csh` is new (version 3.0; try `-h`).  Faults found in it by using it
  on all test programs, and repaired: status 0 when linking failed; the main
  procedure had to have the name of the file; checks were off with `-O2`; two
  links at once disturbed each other; loading order for `-b2`; automatic
  parallel calls made the compiler slower, so they are off unless `-p`.
- `PSC_OPTIMIZED` in `build/shared_compiled.gpr`, set by `make DEBUG=off`, for
  the targets `compiled_a2x_main` and `compiled_a2x_main_with_interp`: `-O2`
  objects in `build/fast_obj`.  The compiler takes 6.6 s rather than 17 s for
  `word_count.adb` (before the change to strings above).
- `Makefile`: `psc-link_names.ads` is chosen by operating system.
- `testsuite/Ada2Y/compiled.py`: compares compiled programs with the
  interpreter.
- `testsuite/Ada2Y/descriptors.py`: checks that all files have the same
  descriptor for a type, so that the linker can keep one.

- A generic unit declared inside a library package could not be compiled: its
  sample has no source file, and the compiler compared a null string. `File` in
  `reflection.psi` now returns an empty string for a null position.

## 5. Tests

- The 33 strict Ada tests pass.  The five suites fail on the same tests as
  before this work: Ada202x 23, ParaSail 10, Sparkel 3, Javallel 0, Parython 1.
  `for_loop` and `simp_loop`, whose output order varies, fail now and then.
- About 28 of the 168 `test-c.sh` tests of ParaSail were run with `pslc.csh`,
  which used the interpreted compiler.  They pass, apart from `memoizing`
  (which fails interpreted too), the order of an error message in `core_real`,
  and the order of a parallel loop in `for_loop`.  The others were not run.
- Not run: ACATS, anything on Linux, `pslc.csh -b1`, `-b2` or `-b3`.

## 6. Seen but not fixed

- Once, on a busy machine, the compiled compiler stopped with a
  `Constraint_Error` ("discriminant ...", `aaa.a2i:4007`) for
  `generic_sharing/use_library_instances.adb`.  Five more runs passed.  Not
  explained; probably a race.
- `user_defined_literal_errors/aspects.adb` is the one program for which
  `compiled.py` still finds a difference.
- Arrays of more than 65,533 elements in strict Ada.
- `lib/parascope.psl` does not compile.
- `pragma Import` in strict Ada is reported as not supported.
