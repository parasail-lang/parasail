# Plan: finalization in compiled code

Status, 2026-12-27: approved. **Steps 1 to 5 are implemented**; the rest is not.

Revised 2026-12-27: objects that are only partly initialized (new in sections 1
and 3, and a new step 2), and scope numbers instead of offsets. Step 3 does not
use the slots of finalizable temporaries, as was planned, but variables; section
3 says why.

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
(The next two points describe the state before step 1.)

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

### What the interpreter got wrong: partial initialization

This describes the state before step 2, which corrects all of it.

An object was registered only when it was complete. If an exception stops the
initialization, the parts that were done were **never finalized**. Tried on
2026-12-27, with `T` controlled and `Rec` a record with three components of `T`:

| What fails | Must be finalized | Interpreter | GNAT 15.1 |
|---|---|---|---|
| `Initialize` of the third component of a record | 2, 1 | nothing | 2, 1 |
| The same in an array | 2, 1 | nothing | 2, 1, then 0, 2, 1 |
| `Initialize` of a controlled record, components done | the components, not the record | nothing | right |
| Third component of a record aggregate | 2, 1 | nothing | nothing |
| Second `Adjust` in the copy of a record | the first copy; `Program_Error` is raised (RM 7.6.1(16)) | nothing; the original exception | all three copies; `Program_Error` |
| `Initialize` of the third component, `new Rec` | 2, 1 (I am not sure that it has to be at once) | nothing | not reached |

So GNAT cannot be the reference either; the expected
output of these tests follows the RM.

One more mistake, found during step 1 and older than it: the temporary in the
bound of a loop, `for I in 1 .. Make (1).N loop`, is never finalized.

Three others, also older, have been fixed (2026-12-27; tests `branches.adb` and
`case_initial.adb` in `testsuite/Ada2Y/declare_expressions`):

- `X : Rec := (case N is when 0 => B, when others => New_Rec);` failed with
  "erroneous memory access", also without controlled types. The selector was
  stored in the slot of `X`, whose null value gives the region. It is now stored
  in the next slot, as for `if`.
- An object declared in a branch of a case expression was finalized before the
  value of the case expression was used, since the pre-codegen pass did not add
  up `Num_Finalizable_Temps` for `case`.
- `Val ((if B then V else Make (7)))`: the result of `Make` was never finalized.
  Whether the value is a new object depends on the branch, so now the branch
  registers it, as a temporary of the scope of the call (`New_Results`,
  `Start_Branch`, `Finish_Branch`). The same holds for case and declare
  expressions.

### What it gets right: a composite object is one entry

A complete object has one entry on the stack, whatever its parts are. `Walk` is a
deep finalization: the object itself, then its components in reverse order. It
looks at the *current* value: components of absent variants are null, and are
skipped. After `V := S`, where `V` had three controlled components and `S` has
one, just that one is finalized at the end, and no entry had to change.

## 2. Where compiled code stands

This is how it was before step 1. `lib/compiler.psl` left out every `Lifetime_Op`.
Of the 87 programs that `testsuite/Ada2Y/compiled.py` compared then, 14 printed
something else than with the interpreter, 13 of them for this reason. Since
step 5, objects are finalized at normal exits and at the end of the program;
what is missing is finalization when an exception leaves a frame (step 6).

Already usable as it is:

- `Controlled_Ops` is part of the type descriptor in the object file.
- `Walk` calls the operations in a way that works for compiled ones too.
- Allocators and `Unchecked_Deallocation` are run-time routines that call the
  finalization package.

What stands in the way:

1. **Locals are not in the local area.** With VM registers, which are the
   default, a variable is an `alloca` and other values are LLVM values. The front
   end left the register out of the location in a `Lifetime_Op`, so the
   compiler could not find the object (corrected in step 3).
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
   did. A program whose handler raises another exception could fail with a null
   region. Corrected in step 4.
5. **An open master is not abandoned** when an exception leaves a compiled frame
   that has started threads. They could go on using that frame. Since step 4 the
   regions they may use are at least not used again; the rest is for step 6.
6. **The main program** (`call_compiled_a2x_main.adb`) called neither
   `Start_Library_Tasks` nor `Finalize_Library_Objects`. Corrected in step 5.

## 3. Proposed design

### Scopes: a frame and a scope number, not an address

An entry of the stack, and the owner of a task, is identified by

- **Frame**: the address of the local area of the subprogram or block that owns
  it, which compiled code has too (`%_Local_Area`), and
- **Scope**: a number that the front end gives to each construct that can
  finalize something (a block, a statement, an initial value), counting up in
  each routine in the order in which they start. An entry has the number of the
  construct that will finalize it. That is not always the innermost one: the
  object of a declare expression has a slot that was reserved by the enclosing
  statement, and exists until the end of that, since its value can be the result
  of the expression, as in `F ((if B then (declare X : T := G; begin X) else V))`.
  So the scope is recorded when the slots are reserved
  (`Finalizable_Temp_Scope`).

`Finalize_Scope (Frame, Scope)` pops entries while they have the same frame and a
number not lower. `Finalize_Frame (Frame)` pops all entries of the frame.
Neither needs a mark to be saved at run time.

A new entry goes **below** the entries of inner scopes. That matters for
`X : T := F (G)`: `X` belongs to the block and the result of `G` to the initial
value. `X` can be registered before that temporary is finalized, so it is not
lost if that finalization fails.

An earlier version of this plan used the offset of the object. That is wrong for
temporaries: a call gets its slot before its operands do, but its result is
registered after theirs, so offsets do not grow.

The interpreter should use the same rule, so that there is only one, and most of
the change can be tested without the compiler. The tasks in the scope are then
found exactly, without the limit of 1,000,000 words: the owner of an allocated
task is the one whose frame *is* that of the access type.

### Composite objects: parts first, then one entry

The rule:

1. While a composite object is being initialized, each controlled part that is
   done is an object to be finalized, belonging to a temporary master.
2. When the object is complete, that master is dissolved **without** finalizing
   anything, and one entry for the whole object takes its place.
3. If an exception comes first, the parts that are done are finalized in reverse
   order. The object itself is not, since its own `Initialize` did not finish.

A component that is itself composite follows the same rule, and is then one part
of the outer object. A later assignment changes no entry, even if the new value
has other components, since the cleanup looks at the value it finds.

This is how step 2 does it. It needs fewer instructions than planned, since the
run-time handles a failure of `Initialize` and `Adjust` itself.

| Action | Emitted | Effect |
|---|---|---|
| `Start_Object` | after `Create_Obj_Op`, if a component other than the last one has a controlled part | pushes an entry for an incomplete object |
| `Register_Part` | after an operand that the operation will make part of its result (`Builds_Array`, `T@Extend`), and for the new value in an assignment while the old one is finalized | pushes an entry for a complete object that will soon belong to another one |
| `Release_Object` | when the aggregate is complete, or after that call | removes one of these two entries; the new owner has the object |
| `Register_Result` | after the result of a function has been stored | the entry is dropped when the function ends normally; if anything fails before that, the result is finalized |
| `Adjust_Target` | instead of `Adjust_Object`, after an assignment | see "Copies" |

An entry has a number `Skip`: that many controlled objects within the object,
counted in the order of `Walk`, are left out because their initialization was not
completed. For an incomplete record it is 1 if the record itself is controlled,
else 0. Components that do not exist yet are null, so `Walk` ignores them.

**Records.** `Emit_Class_Agg` creates the object first, with all components null,
and then fills in one after the other; `T@Init` does the same, being an
aggregate. So one entry for the incomplete object has the effect of one for each
part. After `T@Init` the caller calls `Initialize` (`Initialize_Object`). If that
fails, the run-time finalizes the components at once (`Clean_Up`).

**Extensions.** The operands of `T@Extend` are registered one by one. A default
ancestor part is incomplete, since its `Initialize` is not called. The body of
`T@Extend` only moves them, so it registers nothing.

**Arrays.** An aggregate is a chain of calls of operations such as `Put_Nth`,
which take over their operands. Each operand, also the array so far, is
registered, and released after the call. If the call itself fails, as for a wrong
length, they are finalized.

`"fill_range"` calls back into the program for each component. It fills a new
array, which only has these components, within a call of the built-in
`Fill_Array`. This has a handler that finalizes what is there. It does not depend
on the frame of its caller, so that it should work in compiled code as it is.

**Copies.** If one `Adjust` fails in an initialization, those that were done are
finalized; in an assignment statement the remaining ones are still called. Both
then raise `Program_Error`. `Walk` finalizes in exactly the opposite order in
which it adjusts, so the number of calls that were done determines `Skip`.

**Declarations.** The object is registered before the temporaries of its initial
value are finalized, but below them.

**Allocators** need nothing: the value is complete when `New_Object` is called.

Not covered: a value that is read by `T'Input` when the stream ends in the middle.
Not looked into.

### The cleanup routine of a type

Each type with controlled parts has a deep cleanup, top-down: its own `Finalize`,
then its parts, last one first. We have one routine for all types, `Walk`, which
reads the type descriptor, rather than generated code for each type. The entry
points to the word that holds the object, and the header of the object names its
type, so a class-wide object gets the cleanup of its actual type.

I propose to keep that. A generated routine would be faster, and could be added
later as one more operation in the descriptor, without a change to the stack.

An assignment needs nothing special for components that appear or disappear. The
whole target is finalized, with all the components it has at that time; it is
overwritten with a copy of the source; and the result is adjusted, with all the
components it has then. A component that was only in the old value has been
finalized with the others, and takes no part in the adjustment.

`Walk` has to know which components a value has. It does not evaluate the
discriminants, but relies on how values are represented: **in every value, a
component that does not exist is null**. This concerns whatever builds a value
(aggregates, `T@Init`, stream input); a copy has it from its source. It is not an
extra action when an object changes its shape. If a later representation does
not have this property, `Walk` must use the discriminants instead.

### Objects: memory for what can change

Since step 3, the location in a `Lifetime_Op` includes the VM register, and it is
always one that has an address in compiled code: a variable, a component, a
parameter, or something reached through a pointer. `Emit` has an assertion for
this. Only `Finalize_Scope` has no object.

| Action | In compiled code |
|---|---|
| `Register_Object` | Pass the address of the variable, since an assignment replaces the word in it. An object with a controlled part is never small, so a constant is a variable too |
| `Register_Temp` | Pass the address of the variable for the temporary (see below) |
| `Initialize_Object`, `Adjust_Object` | The same. The result is read from the variable after this, since `Initialize` can assign to the whole object |
| `Finalize_Object` | Pass the address of the target |
| `Start_Object`, `Register_Part`, `Release_Object`, `Register_Result` | Pass the address of the word for the object. `Release_Object` has the same variable as the action it cancels |
| `Adjust_Target` | As `Adjust_Object` |
| `Finalize_Scope` | Pass frame and scope number |

An LLVM value cannot be set twice and has no address. So if the register that is
to receive the object is not a variable, the front end makes a new one that is
(`Copy_To_Variable`): a `Declare_Obj_Op`, which the compiler turns into an
`alloca`, and a `Copy_Word_Op`. A result to be initialized or adjusted goes to
the variable first, and from there to its destination. For the interpreter, both
registers stand for the same word of the local area, so it copies that word to
itself. Class aggregates were already done like this.

Subprograms with a `Lifetime_Op` are not expanded inline.

All actions are calls of one exported routine,
`_psc_lifetime_op (Context, Action, Frame, Scope, Address)`. All compiled frames
of a thread share a context, which does not know their local areas, so each
passes `%_Local_Area` to identify itself. The interpreter still uses
`Context.Local_Area`.

**Why not the slots of finalizable temps?** The plan was to use the *finalizable
temps*, made for ref objects with an `"end"` operation. The pre-codegen pass
counts them (`Num_Finalizable_Temps`), a statement reserves their slots, and each
gets a register that is a variable. What compiled code needs is only the variable.
The slot is a word of the local area, for the interpreter alone, and there an
entry of the stack holds the value of a temporary, so that its word can be used
again. Counting would have to agree exactly between the two passes for every kind
of expression, and a mistake would overwrite another object. So temporaries get a
variable, but no slot. A temporary that is passed by reference has a slot, as
before, which is a variable.

The part that *finalizes* these temps (`Finalize_Result_And_Ref_Operands`) is not
used for this. It emits calls in line, which an exception skips, it does so right
after the call rather than at the end of the statement, and it goes through the
operands first to last.

### Leaving a frame normally

The compiler has four places where it ends a frame (return, exit, exit through
several levels, and a thread that has to stop). Each calls `Finalize_If_Needed`
for the region. Before that, it now calls
`_psc_finalize_frame (Context, %_Local_Area)`, if the subprogram or nested block
has a `Lifetime_Op`.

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
A new block starts after each `invoke`. The few `phi` instructions refer to blocks
without calls, so splitting is safe. Calls of LLVM intrinsics remain calls.

One landing pad for each frame is enough, also with many components: the stack
knows which parts are done. But more frames need one than before. Every `T@Init`
and every aggregate with controlled parts registers something now, even if the
result is only passed on.

**Which frames get a landing pad:** those that register an object, start threads,
or have a region. The last kind is by far the most common. It could be left to
the boundary instead: note region and open master when a thread or handler
starts, and release every region above it when an exception arrives. That is what
was done, with landing pads only for the first two kinds, and only in Ada files.
The compiler collects them in `Needs_Landing_Pad`, when it looks through the
instructions of a routine for nested blocks.

`_psc_unwind_frame` (`Unwind_Compiled_Frame`) first releases the regions of the
frames without a landing pad that the exception has skipped, so that the region of
its own frame is the current one again. An additional parameter says whether the
frame has a region.

Implemented (step 4) in `Call_Compiled_Routine`, through which every call from the
run-time to compiled code goes: threads, handlers, calls through a descriptor or
a type, and so also callbacks from built-ins that catch an exception, such as
`"fill_array"` and the entries of tasks. It notes the innermost region of the
server, the region and open master in the context, and the master of the thread.
When an exception comes out, `Restore_After_Exception` releases the regions above
in one pass, puts the four back, and the exception goes on. (Releasing each one to
the next, as at the normal end of a frame, took 30 seconds after a stack overflow
with 30000 regions, since the time grows with the square.) If a skipped
frame has an open master, nobody has waited for its threads, so its region and
those around it are taken off the list but not used again. With the landing pads
of step 6 this should not occur any more.

`Call_Compiled_Routine` notes the height of the finalization stack too, and
`Forget_Above` drops the entries above it, without finalizing the objects, whose
memory is gone. All frames with entries have a landing pad, so there should be
nothing left to drop.

### Allocated objects whose type is local to a subprogram

An allocated object used to be finalized at the end of the program. If its
`Finalize` is declared in a subprogram, that is too late: the frame it refers to
is gone. In compiled code this crashed, and the interpreter called `Finalize` with
a frame that was no longer valid, or did not call it at all.

Elaborating an operation of a type in a subprogram records its frame (see
[ada_exceptions_and_finalization.md](ada_exceptions_and_finalization.md), "Local
types"). Allocating an object looks up the frames of its `Finalize` operations,
and the innermost one becomes the owner of the object. When that frame is left,
normally or by an exception, `Finalize_Frame` finalizes its own objects and then
the allocated objects it owns, last one first. At first, the owner was looked up
when the frame was left. That was wrong if several tasks executed the subprogram,
since the first one to leave finalized the objects of the others.

### The collection of a local access type

An object allocated for an access type that is declared in a subprogram or block is finalized when
that scope is left (RM 7.6.1 (11)), wherever its own type is declared. `Type_Decl_Action` declares a
variable, whose address identifies the collection, and `Register_Collection` puts an entry for it on
the stack of objects. `Note_Collection` comes just before each call of `"new_object"`, and makes the
collection the owner of the object. When the entry is reached, `Finalize_Owned` finalizes the
objects that are left, last one first. A derived access type shares the collection of its parent.
Tasks in such objects belong to the scope of the access type, too (RM 9.3 (2)).

Two differences remain. The collection has the place of the declaration of the type, not that of
its freezing point (11.2/3), so an object declared between the two is finalized before the
collection. And anonymous access types have no collection of their own.

### Library-level objects and the end of the program

`call_compiled_a2x_main` calls `Start_Library_Tasks` before the main program and
`Finalize_Library_Objects` after it, also if it ends with an exception, as the
interpreter does.

Library-level objects are elaborated by the *compiler*, in its front end. Their
values are written into the object files: a variable as part of the type
descriptor of its package, a constant as a global of its own. So the program has
to be told which of them to finalize, and in which order:

- `Register_Library_Object` in the front end records the names of the objects with
  controlled parts, in the order of elaboration.
- The file with the main program has this list of names
  (`_psc_add_library_object`). It also has the type descriptors that these objects
  belong to, since otherwise the object of an instance that nothing refers to
  would not exist.
- A file with such a constant says where it is (`_psc_define_library_constant`).
- When all files have been initialized, `Register_Library_Objects` looks for each
  name and registers the object. An object that is not in the program is ignored.

The compiler itself must not finalize these objects or start library-level tasks.
It did both, since the interpreter treats its command as a main program, so that
a `Finalize` that prints something did so during compilation. Now a main program
in ParaSail leaves the library level of strict Ada alone.

## 4. Steps

Each step ends with the checks named, an update of this note, and a commit. The
first three leave compiled code as it is.

Where a step says ACATS, that means a random part of it and the ACATS_2Y tests. The
whole of ACATS is run when a major task is complete, so after steps 2 and 8.

1. **Frame and scope number in the interpreter. Done.** The stack,
   `Finalize_Scope`, and the owners of tasks in `psc-interpreter-tasking.adb`.
   `Start_Scope` and `Finish_Scope` in the front end replace
   `Emit_Scope_Finalization`. The new actions are declared, but not emitted.
   *Checked:* all language suites pass the same tests as before. In ACATS 4.2 only
   tests that depend on timing differ (C93005E, C954010, C954016, C954017,
   C980001, CXAIB07), and the first five also vary with the old version. For
   155 programs and the ACATS tests of C3, C7 and C9, a special build compared
   the old rule with the new one at each `Finalize_Scope`. This showed one
   difference, for declare expressions within conditional expressions, which is
   now a test (`declare_expressions/in_conditional.adb`). The compiler was
   rebuilt; `compiled.py` finds 86 programs the same and 20 different. 16 of
   these need finalization, and the other four (`handlers`, `old_values`,
   `kinds`, `aspects`) give the same results with the old version.
2. **Partial initialization in the interpreter. Done.** See "Composite objects"
   in section 3 for what was implemented.
   *Checked:* the tests in `testsuite/Ada2Y/partial_initialization`, whose expected
   output follows the RM; all language suites; the whole of ACATS 4.2 and
   ACATS_2Y, with no regression (C760010 passes now); and `compiled.py`, where only the new tests are
   different, since they need finalization. An array aggregate with a loop takes
   about a quarter of the time it took, or half for a short one. Record
   aggregates with controlled parts take about 20% longer.
3. **Registers in the front end. Done.** See "Objects: memory for what can
   change" in section 3.
   *Checked:* all language suites, a sample of 250 tests of ACATS 4.2 with all of
   C7, ACATS_2Y, and `compiled.py` with no new difference (`old_values` and
   `divide_and_conquer` vary from run to run). The interpreter is not slower.
   A trial version of the compiler, not kept, loaded the word at the location of
   every `Lifetime_Op`: it found an address for each of them in the libraries and
   in all test programs, LLVM accepted the code, and the programs did the same.
   Step 5 needs the two changes made for that in `compiler.psl`: use
   `Get_Locator_Ptr` for the destination, and in `Apply_To_Locators` mark it as
   an address, for objects of enclosing blocks.
4. **Regions and masters after an exception. Done.** See "Leaving a frame by an
   exception" in section 3.
   *Checked:* two new tests, `exceptions/regions.adb` and
   `exceptions/raise_in_handler.adb`, which both failed with a null region before.
   With 3000 rounds of a program like `regions.adb`, the memory needed no longer
   grows with the number of rounds. No ParaSail test of the compiler
   is lost; ten fail, with the old version too, and two of these never end.
   `compiled.py` has no new difference; all language suites; a sample of
   ACATS 4.2 and all of ACATS_2Y.
   *Found, not corrected:* `return F (X);` in a block with a handler, in a function
   that has a handler too: if `F` raises an exception, the caller gets
   `Program_Error`, whether the inner handler handles the exception or not. With
   only one of the two handlers it is right. The front end emits
   `Prepare_To_Exit_Parallel_Op` before it evaluates the expression. The
   interpreter and compiled code do the same.
5. **Normal exits. Done.** See "Leaving a frame normally" and "Library-level
   objects and the end of the program" in section 3.
   *Checked:* a new test, `library_finalization`, whose three programs do the same
   with GNAT, the interpreter and the compiler. `compiled.py`: 104 programs are the
   same, 14 different (before: 90 and 26). `collections`, `controlled_components`,
   `lower_case` and `tree_sort` are the same now, and so are
   `dining_philosophers`, `map_reduce`, `parallel_qsort` and
   `divide_and_conquer`; those that use tasks, `tree_sort` and `collections` were
   run 20 times. `descriptors.py`; all language suites; the compiler tests of
   ParaSail; 250 tests of ACATS 4.2 (seed 754975) and all of ACATS_2Y.
   *Still different:* `lifetimes`, `cleanup`, `leaving` and the tests of step 2,
   which raise exceptions (step 6); `pipeline`, `prime_sieve` and `rendezvous`
   (step 7); and `kinds` and `aspects`, which have other causes. For step 7: a
   block with a handler is executed by another server than its frame in compiled
   code. `Activate_Tasks` looks for tasks created by its own server, so the tasks
   of a main program with a handler are never activated, and nothing is reported.
   In `prime_sieve`, a protected call from a task fails a length check in
   `Tasking.Run`; the cause is not known.
   *Found, not corrected:*
   - `P : Ptr := new Integer'(5);` at library level leaves an address of the
     compiler's own memory in the compiled program.
   - The interpreter never elaborates an instance of a generic without parameters
     in a library package, if nothing refers to it.
   - The interpreter elaborates library-level constants and instances when they
     are first needed, so they can be finalized in another order than with GNAT.
     Compiled code follows the interpreter.
   - `a2xc.csh` looks for the comment "Lifetime_Op omitted" to warn about
     finalization. The compiler no longer writes it, so there is no warning about
     objects that are not finalized after an exception. Step 8 removes the test.
6. **Landing pads. Done.** See "Leaving a frame by an exception" and "Allocated
   objects whose type is local to a subprogram" in section 3. The second was not
   planned; `assignments` and `copies` failed without it.
   *Checked:* `cleanup`, `leaving`, `lifetimes` and all tests of step 2 give the
   same output compiled as interpreted, among them `aborts`, where a task is
   aborted while it initializes an object. New tests: `exceptions/unwinding.adb`
   (recursion, a handler in between, a failed check, a `Finalize` that raises, a
   handler in a `Finalize`) and `library_finalization/local_collections.adb`; both
   do the same with GNAT. The other checks were made together with those of step 7.
   *Building the compiler:* a change to the components of a type in the sources of
   the compiler, such as `LLVM_Top_Level_Op`, needs `a2xc.csh -i -O2 -b2` first.
   The old compiler program has a type of that name itself, and uses its own
   descriptor for the new one, so objects are created too small.
   *Found, not corrected:* if a `Finalize` raises an exception while another one is
   being propagated, the original one goes on, in the interpreter and in compiled
   code. By RM 7.6.1(20) it should be replaced by `Program_Error`, as with GNAT.
7. **Tasks. Done.** The problems left were not about finalization:
   - `Tasks_Are_Used` tells the scheduler not to give a block with a handler to
     another server, since the number of the server identifies the task. The front
     end sets it, so it was never set in a compiled program, and the tasks of a
     main program with a handler were not activated. Now the run-time sets it when
     tasks are created (`Note_Use`).
   - Two operations of a module that are imported from the same built-in shared one
     entry of the routine table, and so the parameters of the last one. The calls of
     the entries of a task are such operations. If `Total (X : out Integer)` came
     before `Stop`, the call of `Total` did not pass `X`. The interpreter does not
     use this information. `Install_Code` now gives each its own entry.
   - An exception raised by the run-time in a thread without a region, such as
     `Tasking_Error` for a call of a completed task, failed because there was no
     region for its message.

   *Checked:* a new test, `tasks/task_cleanup.adb` (the same with GNAT): a handler
   beside a task, abort of a task with objects in nested calls, and exceptions that
   leave a task body, an accept statement, a protected procedure and an entry
   body. This and all programs named in the plan, `dining_philosophers`,
   `map_reduce`, `parallel_qsort`, `pipeline`, `prime_sieve`,
   `divide_and_conquer` and `rendezvous`, were right 20 times out of 20.
   `compiled.py`: 120 programs are the same and one is different, `aspects`, which
   is illegal: its errors are reported, but the exit status is 0, so it is not
   skipped. (`kinds` had the second problem above.) `descriptors.py`; all language
   suites; the compiler tests of ParaSail; 250 tests of ACATS 4.2 (seed 106950) and
   all of ACATS_2Y.
8. **Finish. Done.** The warning in `a2xc.csh` is removed, and the notes are up to
   date.
   *Size and speed:* the code of an object file is 2 to 7 % larger with landing
   pads (6 example programs that have them), and the same if no function needs one.
   They cost no measurable time: 2,000,000 calls of a function with a controlled
   object take 6.25 s with and without them (median of 7 runs, `-O2`, macOS arm64).
   To compare, `invoke` was replaced by `call` in the generated LLVM file.
   The object is what costs time, about 3 microseconds for each call: without
   it the program takes 0.8 s. A profile shows locks, and trampolines for
   nested subprograms in the run-time (`sys_icache_invalidate`). Neither has
   been improved.
   *Each program 20 times* (`compiled.py -n 20`): 117 of the 120 correct programs
   were the same every time, on a busy machine. The others:
   - `spin_lock` was wrong in 26 of 30 runs by itself. `Atomic_Clear` was an ordinary
     store in compiled code, and another processor could see it before earlier
     stores. It uses the atomic exchange now, and 60 of 60 runs are right.
     An assignment to an object with aspect `Atomic` is still an ordinary store.
   - `stack_overflow` takes 9 s, and once took more than the limit of 30 s, which is
     90 s now. Each nested region goes through all enclosing regions to look for a
     free chunk, so the time grows with the square of the depth; compiled code gets
     much deeper than the interpreter before the stack is full. Not changed.
   - `map_reduce` stopped once with "Large object has null region chunk", the race
     described in section 4. It did not happen in 300 more runs.

   With these changes, all programs of these topics were right 20 times out of 20.
   *ACATS, chapter 7, compiled with `-O1`:* 32 of the 36 tests that pass with the
   interpreter pass compiled as well, and the others fail in the same way as with
   the interpreter. Of the tests of finalization (C760 and C761) only C761001 is
   different. The four have causes that have nothing to do with finalization:
   - C761001: a task or protected object at library level; see below (done since).
   - C730A01 and C730A02: endless recursion (`Storage_Error`) in an operation that a
     private extension of a generic formal type inherits.
   - C730004: `llc` rejects the code, since two functions have the name
     `c730004_0.c730004_2.file_dir$Init`.
   *Linux* was not tried; there was no machine for it.
   *Whole ACATS with the interpreter:* 17 of 2750 results were different. Repeated
   by themselves, all were passed, better than before, or known to vary, except
   CB1010C and CB1010D. These hung since step 7, which executes a block with a
   handler on the server of its frame, here the main thread. The interpreter did
   not check the stack of the main thread, only of the others, so that too little
   was left to handle the exception. A program with a task could already hang
   before. The size of that stack is now taken from the system
   (`Record_Main_Stack`); CB1010A is passed as well, for the first time. New test:
   `tasks/overflow_with_task`. After this correction: all language suites, all of C9 and
   CB, 250 other tests (seed 193363), all of ACATS_2Y and all of `compiled.py` once
   more. The whole of ACATS was not repeated.

Done when all programs of `compiled.py` print the same as with the interpreter,
20 times each. That is so, but for the rare race in `map_reduce` and the new
`overflow_with_task`, which needs a stack check in compiled code (step 2 of
`ada_compiler_plan.md`).

### Tasks and protected objects at library level, compiled

The compiler elaborates library packages, so it also creates their tasks and
protected objects. Only the *number* of such an object gets into the program,
where nothing with that number exists. So the program creates these objects again
when it starts, before the library-level tasks are activated:

- `Register_Library_Object` in the front end also remembers the names of objects
  with parts that are tasks or protected objects. They are in the same list as the
  objects to be finalized, so the file with the main program names them
  (`_psc_add_library_object`) and has their type descriptors.
- `Tasking.Recreate_Parts` goes through the value of each object. A component of
  type `A2X.Core.Tasking.Handle` marks a task, and one of type `Lock` a protected
  object; the component before it is the number, and gets a new one.
- For each type of which there are library-level tasks, the file with the main
  program also names the routine of the body and its static link
  (`_psc_add_library_task`). `Library_Task_Body` makes an operation descriptor.
- `a2xc.csh` runs the front end with `-compiling`. Without that, a package body with
  statements activates its tasks before them, as it should, but in the compiler.
  With it, such tasks stay as they are, and the program activates them.

`T@Constraint`, a hidden constant with the discriminants of `X : T (3)`, holds the
same task as `X`. It is not registered any more. So a controlled object with a
discriminant constraint at library level is no longer finalized twice, which
happened in the interpreter as well.

Tests: `testsuite/Ada2Y/library_tasks`, and `library_finalization/constrained.adb`.

What still differs, since the compiler elaborates library packages:

- The statements of a package body are executed by the compiler, before the tasks
  start. If they call an entry of a library-level task, then `Program_Error` is
  raised, in the compiler. Only elaboration by the program itself would solve this.
  (An exception in the elaboration of a package used to leave the interpreter and
  the compiler hanging, since nobody stopped its servers. `Analyze` does it now, and
  the exit status is 3; test `library_finalization/in_elaboration`.)
- `P : Ptr := new T;` at library level leaves an address of the compiler in the
  program (see step 5), also if `T` is or has a task or protected object.

*Checked:* all language suites; `compiled.py`, and 20 times for the topics with
tasks and finalization; 250 tests of ACATS 4.2 and all of ACATS_2Y interpreted; and
for the first time all of C9 *compiled* (with C761001 and CXC). That found, and
this step also corrects:

- `delay until` was rejected with `-fold-case`, so always when compiling.
  `Until_Time` was missing from the names with a fixed spelling (`tasks/delays.adb`).
- A check that fails in a compiled barrier or protected operation is a plain Ada
  exception, which `Tasking` did not expect, so the program could hang
  (`tasks/failed_checks.adb`).
- Any other exception that leaves `Analyze_Library` is reported now, rather than
  leaving the compiler hanging.

What remains is listed in step 3 of `ada_compiler_plan.md`. The compiler of the
commit before this one fails for the same tests.

### Risks

- **Linux.** The personality routine is in another library there. The `uwtable`
  attribute turned out not to be needed for unwind tables. If that fails, the second alternative above would
  do for the frames that register objects.
- **Threads that move.** The stack belongs to a server. A thread is executed by one
  server from start to end, and a server that waits runs others on top of it, so
  the order is right, in the interpreter as in compiled code. A
  change in scheduling would break this.
- **Parts made by other threads.** If components are evaluated in parallel, a part
  could be registered on the stack of another server than its object. For types
  with controlled parts the evaluation has to be sequential. It is in the tests
  of step 2, also in the loop of `"fill_range"`. Not tried with implicit parallel
  calls turned on.
- **The race "Large object has null region chunk"** is older than this and not
  explained. Step 4 might show whether part of it comes from regions that were not
  released; I would not count on it.
- **Differences from Ada that remain**, listed in `ada_rts_notes.md`, such as one
  `Adjust` and `Finalize` fewer for `A := Make (7)`. Compiled code will do what the
  interpreter does, no more.

## 5. Questions for review

1. **Landing pads** for exceptions: is that all right? It is the largest decision,
   and ties the compiler to the exception mechanism of the platform.
2. **Changing the interpreter as well** (step 1), rather than having one rule for
   each. It touches code that all five languages use. I recommend it.
3. **Regions after an exception** (step 4) at the thread boundary, rather than a
   landing pad in every frame with a region. I recommend the boundary.
4. **Linux**: is it needed soon? Then the small experiment should be repeated
   there before step 6.
5. **One incomplete entry** for a record under construction, rather than one entry
   for each part. The effect is the same, since missing components are null. I
   recommend it.
6. **One cleanup routine for all types** (`Walk`), rather than a generated one for
   each. I recommend it for now.
