# Plan: the LLVM-generating compiler for strict Ada

The compiler is the ParaSail program `lib/compiler.ps?` with
`lib/llvm_printer.ps?`, `lib/reflection.ps?`, `lib/type_desc_llvm_utils.ps?`
and `lib/psvm_debugging.psl`.  It reads PSVM instructions through the
reflection interface and writes an LLVM file for each source file.
`bin/a2xc.csh` is the command that uses it for Ada.

Related notes:

- `design/ada_compiler_fixes.md`: every fix made while preparing this plan
- `design/type_descriptor_sharing_plan.md`: one copy of each type descriptor;
  its steps 1 to 3 are done

## 1. Where we are (2026-12-26)

The compiler works for strict Ada, apart from finalization.  Of the 75 correct
programs in `testsuite/Ada2Y` and `ada_examples`, 64 print the same when
compiled with `-O2` as with the interpreter, and one more
(`divide_and_conquer`) does so only sometimes.  The other ten, and that one,
all use finalization, which compiled code leaves out; step 1 is about that.

    bin/a2xc.csh -O2 -b3                    # once: library and compiler
    bin/a2xc.csh -O2 -o prog main.adb       # compile and link a program
    python3 testsuite/Ada2Y/compiled.py     # compare with the interpreter

If there is no `bin/a2x_compiler.exe` yet, the interpreter runs the compiler.

| What | Time |
|---|---|
| Compiler compiles the libraries (`-b1`: `aaa.a2i`, `aaa.psi`, 165 Ada files) | 1 to 1.5 min |
| Compiler compiles itself (`-b2`) | 2 min |
| A small program, compiled natively and linked | about 4 s |
| The same with the compiler interpreted (`-i`, debug build) | 4.5 min |

| Program, seconds | Interpreter (-O0) | `a2xc -O2` | `a2xc -O2 -u` | GNAT -O2 |
|---|---|---|---|---|
| `Fib (32)` | 17.0 | 0.43 | 0.41 | 0.17 |
| Sieve, 10 times 50,000 | 15.3 | 0.69 | 0.66 | 0.20 |

These are single runs, and include starting the program.

How the pieces fit:

- `a2xc.csh` runs the front end with `-fold-case`, so that names in object
  files do not depend on how a user capitalizes them, and the compiler with
  `--closure=FILE`, so that the other units of the program are compiled too.
- Each `.ll` file has an initialization routine that rebuilds strings, type
  descriptors and constants from streams, and registers compiled operations.
  The linker keeps one object for each string and type descriptor.
- The program is linked with `lib/ada_rts.o`, `lib/aaa.a2i.o`, `lib/aaa.psi.o`
  and the run-time.  With `-O1` and up the run-time is the optimized one in
  `build/fast_obj`, otherwise the one in `build/slow_obj`.
- A handled block is a thread of its own master.  A compiled exception unwinds
  as the Ada exception `Raised_In_Program` to the boundary of the thread.
- The run-time and compiled code depend on the same stream format.  After a
  change of a streamed type in `psc-interpreter.ads`, redo `-b3` with the
  interpreter (`-i`), since the old compiler program writes the old format.

## 2. Steps

Each step ends with `compiled.py`, the regression suites, and an updated note.

### Step 1: finalization (the largest gap)

It is not only about controlled types: a task master is a controlled object,
so without finalization a program does not wait for its tasks.  This is what
makes `map_reduce`, `parallel_qsort`, `rendezvous` and others go wrong.

The front end already emits `Lifetime_Op`; the compiler writes a comment
"Lifetime_Op omitted", and `a2xc.csh` warns.  The interpreter calls
`Finalization.Perform (Context, Lifetime, Address, Mark)`.  Needed:

1. An exported run-time routine that does the same given an address and a mark.
2. Objects with a lifetime must be in memory.  The compiler keeps locals in
   LLVM registers where it can; the target of a `Lifetime_Op` must be treated
   like one whose address is taken.
3. A mark for each scope.  The interpreter uses the address of the first local
   in its local area, and expects later scopes to have higher addresses.  The
   C stack grows the other way.  Use a counter kept in the context instead, and
   use it in the interpreter too, so that there is one rule.
4. Leaving a scope by an exception.  Where compiled code catches the exception
   at the thread boundary, finalize down to the mark recorded on entry, before
   the handler runs.  A frame without a handler needs nothing of its own.
5. Masters left open by an exception: the interpreter does
   `Abandon_Open_Master`; the compiled path must too.
6. Library-level objects: `Register_Global` during initialization, and
   `Finalize_Permanent` at the end of `call_compiled_a2x_main`.

Done when all 75 programs agree, also when each is run 20 times.

### Step 2: exceptions

- Source position in messages.  The interpreter prints `file:line:column`;
  compiled code does not know it.  Pass the position to the checks, or emit
  LLVM debug locations and find the line only when an exception is raised.
- Make the messages of failed checks the same in both.
- A stack check for compiled code (the interpreter has one for each call).
- Linux: unwinding through LLVM frames has only been tried on macOS arm64.
  Functions probably need the `uwtable` attribute there; test early.

### Step 3: run ACATS compiled

Add a mode to `testsuite/ACATS` that compiles and links each executable test.
The goal is that no test passes when interpreted and fails when compiled.
Linking has to become faster first (step 4), since links are done one at a
time.

### Step 4: a proper build

- `make a2xc`: build the interpreter with `DEBUG=off`, do `-b3`, install the
  script, compiler and libraries in `install/`.  A full bootstrap with the
  optimized interpreter took 3 to 6 minutes.
- A list of what each object file was compiled from, to rebuild only what
  changed, and to refuse to link files made for different libraries.
- Link without `gprbuild`.  Every link binds the run-time again, and only one
  can be done at a time; the script uses a lock.  Make the run-time one archive
  with its binder file, and call the linker directly.
- Linux: nothing has been run there yet.  Known differences: `flock` instead of
  `lockf` (the script tries both), and link names have no extra underscore
  (`semantics/psc-link_names-common.ads`).
- Run `compiled.py` in CI once step 1 is done.

### Step 5: speed of the code, and of the compiler

Code:

- Range checks call the run-time (`_psc_check_range`).  Emit the comparison
  inline and call only on failure.  Overflow checks already use the
  `with.overflow` intrinsics.
- Checks that the front end can prove should not be emitted at all.
- Many operations of predefined types are calls of builtins; the frequent ones
  should be instructions.

Compiler:

- With the default number of server threads, compiling `aaa.psi` took 174 s;
  with `-servers 1`, 72 s.  The threads seem to wait for locks of the run-time
  (much system time, little progress).  The script now uses `-servers 1`.
  Finding the lock should speed up other parallel programs too.
- `Contains` in `LLVM_Top_Level_Op` indexes strings a character at a time.
- Some operations of sets are still interpreted in the native compiler:
  `Countable_Set.Remove_Any` ends up in `Execute`.  Find out which routine has
  no compiled version, and why.

### Step 6: LLVM version

22.1.6 is installed and works.  Homebrew has 23.1.8, one major version on.
Suggested order: get steps 1 and 2 right with 22, then:

- Write `ptr` instead of `i64*`, `i64**` and so on.  LLVM 22 still accepts
  typed pointers in text and turns them into `ptr`, but that is not something
  to count on in a later version.  With `ptr` most `bitcast` instructions
  disappear.  LLVM 15 becomes the minimum.
- Then upgrade to 23, and compare with `compiled.py` and the `test-c.sh`
  tests of ParaSail.  Try the present output with 23 first: if it is accepted,
  the two changes are independent.
- Have `a2xc.csh` and `pslc.csh` check the version of `llc`.
- Try `opt -O2` before `llc`.  `llc -O2` alone does no inlining and no loop
  optimization.  This may be the cheapest way to faster code.

### Step 7: not planned yet

- Compiled code with the debugger (`-g` is accepted, untested for Ada).
- ParaScope as a source of proofs.  `lib/parascope.psl` does not compile at
  present (errors at lines 2385 and 2422; the cause is not known).

## 3. Order

Steps 1 and 2 first, since they are about correct results; then steps 4, 3, 6
and 5.  (The type descriptor plan, steps 1 to 3, has been carried out.)  Measuring `opt -O2` (step 6) is small and can be done at any time.

## 4. Things to know

- The compiler is loaded into the same environment as the user's program, and
  units are searched for in the user's directory.  A ParaSail file there that
  happens to have the name of something the compiler uses is loaded as well.
- `Enclosing_Frame`, by which a nested operation passed as a parameter finds
  its frame, is overwritten by recursion and by other threads.  The
  interpreter has the same limitation.
- Both `a2xc.csh -b1` and `pslc.csh -b1` write `lib/aaa.psi.o`.  The result of
  the first works for ParaSail programs; the other way around was not tried.
- In strict Ada an array can have at most 65,533 elements, interpreted or
  compiled, since `Basic_Array` has that limit.  A larger one raises
  `Constraint_Error`.  `Big_Array` in the library may be a way out.
- `-O1` and up made the compiler leave out checks, which is what ParaSail
  wants.  `a2xc.csh` keeps them; `-u` leaves them out.
