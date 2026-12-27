# Plan: finalization in compiled code

Status, 2026-12-26: **a plan for review. Nothing in it is implemented.**

This replaces the outline in step 1 of `ada_compiler_plan.md`. Section 1 says
how the interpreter does it, section 2 what is missing in compiled code,
section 3 the proposed design, section 4 the steps, and section 5 the questions
to decide first.

"Finalization" here includes waiting for tasks: the end of a scope waits for the
tasks declared in it, and the same instructions do both.

## 1. How the interpreter does it

### What the front end emits

`Ada.Finalization` has no special syntax. When the type descriptor of a type
derived from `Controlled` or `Limited_Controlled` is built, the indices of its
`Initialize`, `Adjust` and `Finalize` go into `Controlled_Ops`. Whether a type
has a controlled part anywhere (`Controlled_Parts`) is found at run time, when
first needed.

`semantics/psc-trees-semantics-dynamic.adb` emits one instruction, `Lifetime_Op`,
with an action and the location of an object (`Emit_Lifetime`):

| Action | Emitted | Effect |
|---|---|---|
| `Initialize_Object` | after a call of `T@Init`, the default value of `T` | calls `Initialize`; the components were done by their own calls |
| `Adjust_Object` | after a copy of an existing object, an assignment, a slice or a concatenation | calls `Adjust` for the components and then the object |
| `Finalize_Object` | before an assignment overwrites the target | finalizes the old value |
| `Register_Object` | after a declaration of an object with a controlled part | remembers the variable |
| `Register_Temp` | after a parameter that is a new object, such as a function result | remembers the value |
| `Finalize_Scope` | at the end of a statement or of an initial value, if something was registered in it | finalizes what was registered since the start |

`Register_Global` exists but is never emitted. Objects of library packages are
registered by `Register_Library_Object` when they are elaborated.

### What the run-time does

`interpreter/psc-interpreter-finalization.adb` has two lists:

- **A stack for each server**, of the local objects to be finalized. An entry has
  the address of the word that holds the object. For a temporary it has the
  object as well, since that word can be reused.
- **A global table, `Permanent`**, of library-level objects and of objects made by
  allocators. `Unchecked_Deallocation` takes an object out.

`Walk` applies an operation to an object and its parts, using the type descriptor
in the header of the object. It finalizes an object before its components, which
go in reverse order. If a `Finalize` fails the others are still called, and
`Program_Error` is raised at the end.

### How a scope is identified

- `Execute` runs one subprogram or one nested block. It notes the height of the
  stack when it starts (`Finalization_Mark`), and finalizes down to it at the end.
- Inside one `Execute`, the start of a scope is the **address** of its first
  local variable. `Finalize_Scope` pops entries whose address is not lower. This
  works because locals are at increasing addresses in one local area.
- Tasks use the same addresses. `Bind` gives new tasks the address of the object
  just registered, and `Await` waits for those at or above an address. A task made
  by an allocator belongs to the frame of its access type, which is found by
  looking for a master less than 1,000,000 words above that frame.

### Exceptions and the end of the program

- When an exception (the Ada exception `Raised_In_Program`) leaves `Execute`, its
  handler stops the threads of an open master, finalizes down to the mark
  (`Finalize_After_Failure`), and raises it again. A second exception raised by a
  `Finalize` is ignored, and an abort is held off meanwhile. A handled block
  is a thread with an `Execute` of its own, so all this has been done
  before the handler runs.
- At that time the objects still exist: local areas are in the storage of the
  server, not on the C stack.
- `exit`, `return` and `goto` out of blocks end each `Execute` normally. Leaving a
  loop with a procedural iterator is an exception that no handler applies to.
- After the main program, `Finalize_Library_Objects` waits for the library-level
  tasks and finalizes `Permanent`, the last one first.

## 2. Where compiled code stands

`lib/compiler.psl` writes `; Lifetime_Op omitted`. Of the 87 programs compared by
`testsuite/Ada2Y/compiled.py` in its last run, 14 print something else than with
the interpreter, and in 13 of them something was omitted. The other one,
`procedural_iterators/kinds`, prints a wrong number; that is a separate bug, not
looked into yet. In the library, `Ada.Strings.Unbounded`,
`Ada.Exceptions` and `System.Storage_Pools` are affected.

Already usable as it is:

- `Controlled_Ops` is part of the type descriptor in the object file.
- `Walk` calls the operations in a way that works for compiled ones too.
- Allocators and `Unchecked_Deallocation` are run-time routines that call the
  finalization package.

What stands in the way:

1. **Locals are not in the local area.** With VM registers, which are the
   default, a variable is an `alloca` and other values are LLVM values. The front
   end leaves the register out of the location in a `Lifetime_Op`, so the
   compiler could not find the object.
2. **Addresses are not in order.** The C stack grows down, and LLVM places
   `alloca`s as it likes. "At or above this address" means nothing.
3. **An exception removes the frame first.** Compiled frames have no handler of
   their own. They are gone when the exception arrives at the thread boundary, and
   the variables, and objects that the compiler puts on the C stack (which it
   does when it can), may be overwritten by the handler itself. So the outline in `ada_compiler_plan.md`,
   to finalize at the boundary before the handler runs, **does not work**.
4. **The storage region is not given back.** The normal end of a compiled
   subprogram calls `_psc_finalize_stg_rgn`, which also restores
   `Context.Local_Stg_Rgn` and `Open_Master`. When an exception passes, nobody
   does. (Found by reading the code; no program that fails because of it is known
   yet.) Finalization needs a sound region, so this belongs to the plan.
5. **An open master is not abandoned** when an exception leaves a compiled frame
   that has started threads. They could go on using that frame.
6. **The main program** (`call_compiled_a2x_main.adb`) calls neither
   `Start_Library_Tasks` nor `Finalize_Library_Objects`.

## 3. Proposed design

### Scopes: a frame and an offset, not an address

An entry of the stack, and the owner of a task, is identified by

- **Frame**: the address of the local area of the subprogram or block, which
  compiled code has too (`%_Local_Area`), and
- **Offset**: the offset that the front end assigned to the object. It is only a
  number that grows with each declaration, so it does not matter whether
  the object is really there.

`Finalize_Scope (Frame, Offset)` pops entries while they have the same frame and
an offset not lower. `Finalize_Frame (Frame)` pops all entries of the frame.
Neither needs a mark to be saved at the start of a scope.

The interpreter should use the same rule, so that there is only one, and most of
the change can be tested without the compiler. The tasks in the scope are then
found exactly, without the limit of 1,000,000 words: the owner of an allocated
task is the one whose frame *is* that of the access type.

### Objects: memory for what can change

The front end keeps the VM register in the location. Then:

| Action | In compiled code |
|---|---|
| `Register_Object` | The variable must have an `alloca`; pass its address, since an assignment replaces the word in it. A constant that is only a value gets a slot of its own |
| `Register_Temp` | Pass the value |
| `Initialize_Object`, `Adjust_Object` | Pass an address, and read the word again afterwards, since `Initialize` can assign to the whole object |
| `Finalize_Object` | Pass the address of the target |
| `Finalize_Scope` | Pass frame and offset |

An LLVM value cannot be set twice, so the results that are initialized or
adjusted must be variables (`Declare_Obj_Op`) from the start. The front end can
decide this when it assigns the register, by `Has_Controlled_Part` of the type.
Subprograms with a `Lifetime_Op` are not expanded inline.

All actions become calls of one exported routine,
`_psc_lifetime_op (Context, Action, Frame, Offset, Address)`.

### Leaving a frame normally

The compiler has four places where it ends a frame (return, exit, exit through
several levels, and a thread that has to stop). Each calls `Finalize_If_Needed`
for the region. Add `_psc_finalize_frame (Context, %_Local_Area)` before that, if
the frame registers something.

### Leaving a frame by an exception: landing pads

LLVM can run cleanup code when an exception passes a frame. A subprogram or block
that needs it gets a personality routine and one block at its end:

    unwind:
      %e = landingpad { i8*, i32 } cleanup
      call void @_psc_unwind_frame(i64* %_Context, i64* %_Local_Area)
      resume { i8*, i32 } %e

and each `call` in it becomes `invoke ... to label %next unwind label %unwind`.
`_psc_unwind_frame` does what the interpreter does, in the same order: abandon an
open master, hold off an abort, finalize the frame, keep the current exception,
and release the region.

This was tried in a small program, outside the repository (GNAT 15.1, LLVM's
`llc -O2`, macOS arm64): an Ada procedure raises, the LLVM function in the middle
cleans up, and an Ada caller handles the exception. It works for an exception
raised by the program and for a failed check in the run-time, also if the
cleanup raises and handles another exception. 100,000 exceptions, two raised for
each round, took about 3 seconds. It has **not** been tried on Linux.

Why this one:

- *Finalize when the exception is raised, before unwinding.* No change to calls
  is needed. But failed checks inside the run-time are Ada exceptions that do not
  pass one place, and some of them are handled inside the run-time, so we would
  finalize too early.
- *Call the body of the frame through a run-time routine with a handler*, as
  `Execute` does. Portable, but it costs time in each call, and every use of a
  local from the body becomes an uplevel reference.
- *Landing pads* cost nothing unless an exception is raised, except for larger
  code.

In the compiler, all instructions pass through `Add_Instr` in
`lib/llvm_printer.psl`, so `call` can be changed to `invoke` in that one place.
The generated code has no `phi` instructions, so splitting a block is safe.
Functions known not to raise can remain calls.

**Which frames get a landing pad:** those that register an object, start threads,
or have a region. The last kind is by far the most common. It could be left to
the boundary instead: note region and open master when a thread or handler
starts, and release every region above it when an exception arrives. I propose
that, with landing pads only for the first two kinds.

### Library-level objects and the end of the program

`call_compiled_a2x_main` calls `Start_Library_Tasks` before the main program and
`Finalize_Library_Objects` after it, also if it ends with an exception, as the
interpreter does. To be checked: that every library-level object with a
controlled part is registered in a compiled program, in the order of elaboration.
Today this is done where the front end or the run-time computes its value.

## 4. Steps

Each step ends with the checks named, an update of this note, and a commit. The
first two leave compiled code as it is.

1. **Frame and offset in the interpreter.** The stack, `Finalize_Scope`, and the
   owners of tasks in `psc-interpreter-tasking.adb`. Needs an offset in
   `Lifetime_Op`, which is streamed, so the compiler has to be rebuilt with the
   interpreter (`a2xc.csh -i -O2 -b3`).
   *Checks:* all five language suites, `testsuite/Ada2Y`, ACATS (C7*, C9* and the
   whole run). Nothing may change.
2. **Registers in the front end.** Keep the VM register in `Lifetime_Op`, and make
   variables of results that are initialized or adjusted.
   *Checks:* the same, and `compiled.py` with no new difference.
3. **Regions and masters after an exception.** The thread boundary restores them.
   Useful by itself, and a separate commit.
   *Checks:* a program that raises thousands of exceptions through frames with
   strings and arrays; the ParaSail tests of the compiler.
4. **Normal exits.** The run-time routine, `Lifetime_Op` in the compiler,
   `Finalize_Frame` at the four places, and the main program.
   *Checks:* `collections`, `controlled_components`, `lower_case`, `tree_sort`,
   and the programs with tasks but without exceptions.
5. **Landing pads.**
   *Checks:* `cleanup`, `leaving`, new tests: a `Finalize` that raises, an
   exception raised in `Initialize` with part of the objects made, recursion, a
   handler in a `Finalize`, abort of a task that has controlled objects.
6. **Tasks.** Task bodies, accept statements and protected operations in compiled
   code, with exceptions and abort.
   *Checks:* `dining_philosophers`, `map_reduce`, `parallel_qsort`, `pipeline`,
   `prime_sieve`, `divide_and_conquer`, `rendezvous`, each 20 times. If some of
   them still fail, that is a different problem, and gets its own note.
7. **Finish.** Remove the warning from `a2xc.csh`, measure size and speed of the
   code with and without landing pads, compile the ACATS tests of chapter 7
   (C7*) and compare with the interpreter, update `CLAUDE.md` and the notes. Try
   Linux, if there is a machine for it.

Done when all programs of `compiled.py` print the same as with the interpreter, 20 times each.

### Risks

- **Linux.** The personality routine is in another library there, and functions
  need the `uwtable` attribute. If that fails, the second alternative above would
  do for the frames that register objects.
- **Threads that move.** The stack belongs to a server. A thread is executed by one
  server from start to end, and a server that waits runs others on top of it, so
  the order is right, in the interpreter as in compiled code. A
  change in scheduling would break this.
- **The race "Large object has null region chunk"** is older than this and not
  explained. Step 3 might show whether part of it comes from regions that were not
  released; I would not count on it.
- **Differences from Ada that remain**, listed in `ada_rts_notes.md`, such as one
  `Adjust` and `Finalize` fewer for `A := Make (7)`. Compiled code will do what the
  interpreter does, no more.

## 5. Questions for review

1. **Landing pads** for exceptions: is that all right? It is the largest decision,
   and ties the compiler to the exception mechanism of the platform.
2. **Changing the interpreter as well** (step 1), rather than having one rule for
   each. It touches code that all five languages use. I recommend it.
3. **Regions after an exception** (step 3) at the thread boundary, rather than a
   landing pad in every frame with a region. I recommend the boundary.
4. **Linux**: is it needed soon? Then the small experiment should be repeated
   there before step 5.
