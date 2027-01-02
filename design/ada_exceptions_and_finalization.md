# Exceptions and finalization in strict Ada

How the two mechanisms work, how they depend on each other, and what was learned
while making them work. The steps for compiled code, with the alternatives and the
checks, are in `ada_finalization_plan.md`.

## 1. Exceptions

An exception is a type derived from `Exception_Type`; an occurrence is an object
of that type. A block with a handler runs as a thread under its own master, and
the handler is recorded in the master (`Handler_Info`). Whoever waits for the
master runs the handler, after the threads are done.

**Before** (until `d370284`), raising an exception stored the occurrence in the
nearest master with a handler, asked the threads to exit, and *returned*. The code
had to notice that. So execution could go on after a `raise`, failed checks never
came to a handler, and compiled code, which does not test the flag, needed a
mechanism of its own.

**Now** raising an exception never returns:

1. `Raise_Exception_Occurrence` copies the occurrence to the region of the
   handler's master, keeps it as the current exception of the server, and raises
   the host exception `Raised_In_Program`.
2. Each `Execute` and `Execute_Call_Op` on the way catches it, cleans up, and
   raises it again.
3. `Execute_For_Thread` catches it at the boundary of the thread, records it in the
   master, and stops the other threads of that master.
4. `Wait_For_Threads` runs the handler, or raises the exception again in the
   thread that waits. The handler is removed first, so it does not apply to itself.

A failed check in the run-time is a host exception, such as `Constraint_Error`.
With `Strict_Ada_Checks`, `Raise_Failure_In_Program` turns it into an exception of
the program at the same places. ParaSail keeps its own behavior.

Compiled code uses the same routines from the boundary on. In between,
`Raised_In_Program` unwinds the LLVM frames.

## 2. Finalization

- **Types.** A type descriptor names `Initialize`, `Adjust` and `Finalize`
  (`Controlled_Ops`). Whether some part is controlled is found at run time.
- **One instruction**, `Lifetime_Op`, with an action and an object.
- **A stack for each server.** An entry identifies the frame, the scope number within
  the frame, and the word that holds the object. An assignment changes what is in
  that word, not the entry.
- **Leaving a scope** waits for its tasks, then pops the entries of that frame with
  the same scope number or a higher one.
- **`Walk`** finalizes an object top-down, last part first, and adjusts it in
  exactly the opposite order. A part that does not exist is null.
- **Initialization** tracks the parts that are done, and replaces them by one entry
  when the object is complete.
- **Assignment** finalizes the whole target, copies, and adjusts the whole result,
  so components may appear or disappear without a change to any entry.
- **Library-level and allocated objects** are in a table that is finalized at the
  end of the program, last one first.

## 3. Where they meet

An exception must finalize the objects of each frame it leaves, before a handler
runs and while the frame still exists. The order is the same everywhere:

1. stop the threads of an open master of the frame, and wait for them, since they
   can use its objects;
2. hold off an abort;
3. finalize the objects of the frame. An exception raised by a `Finalize` is
   replaced by `Program_Error` after the others have been finalized;
4. put back the current exception, and release the region.

The interpreter does this in `Execute`. A compiled frame that registers objects or
starts threads has a landing pad, which calls `_psc_unwind_frame`; at a normal end
it calls `_psc_finalize_frame`. Both do the same as the interpreter, with the same
routines. A frame that only has a region is skipped, and the next landing pad, or
the boundary of the thread, releases its region.

After the objects of a frame come the allocated objects whose `Finalize` is
declared in that frame, since it cannot be called any more later.

## Local types

A type has one descriptor, even if the subprogram that declares it is recursive or
several tasks execute it. Its operations use the objects of the frame that has
elaborated the type. A call that finds the operation through the descriptor (a
dispatching call, `Finalize`, the body of a local task type) has to find the frame,
too. `PSC.Interpreter.Elaborations` does that, for the interpreter and for
compiled code. There used to be a single pointer for each operation, to the frame
that had elaborated it last. So another task could get the wrong frame, and after
a recursive call there was a pointer to a frame that was gone.

Now each server has a stack of its elaborations, and leaving a frame removes those
of that frame. With only one elaboration of the operation, that is the one. With
several, `Find` takes the first of these that exists:

1. the frame of the caller, or one that encloses it according to the static links;
2. the last elaboration by the task that makes the call. If its server executes an
   accept body, then what was elaborated within the accept body comes first, then
   that of the accepting task;
3. the last one by the task that created this one, from before that time, and so on.

One case remains wrong: a recursive subprogram makes a dispatching call for an
object that belongs to an outer execution of itself, for example one it was passed
as a class-wide parameter. The object does not say which execution that was, so the
operation gets the innermost frame.

## 4. What was learned

About exceptions:

- *A flag is not enough.* Whatever depends on code noticing that it should stop
  fails in run-time routines that call back into the program.
- *A handler needs the static link of its own block*, not the local area of
  whoever waits for it.
- *An exception that leaves a compiled frame skips everything at its end.* The
  region, the open master and the context have to be put back at the boundary.
- *Releasing regions one at a time takes quadratic time* after a deep recursion
  fails. Release them in one pass.
- *Handling a stack overflow needs stack*, about 1 MB is kept for it. The main
  thread has another size than the servers (8 MB on macOS), which matters when a
  block with a handler stays there.
- *A landing pad costs nothing until there is an exception*, but every call in the
  function has to become an `invoke`, or the exception passes it by.
- *`return` must not cancel the other threads too early.* `Prepare_To_Exit_Parallel_Op` came
  before the expression of `return F (X);`, and after it no handler can get an exception. The
  caller got `Program_Error`. In strict Ada it now comes just before `Return_Op`. Only within a
  parallel construct, where several threads can return, does it come before the assignment to the result.

About finalization:

- *Addresses do not give an order.* The slot of a call is reserved before those of
  its operands, but its result is registered after theirs; and the C stack has no
  useful order at all. Hence frame and scope number.
- *A null value for every type* makes partial initialization simple: an incomplete
  object is one entry, and `Walk` ignores what is not there yet.
- *Compiled frames share a context*, so each has to say which one it is.
- *An LLVM value has no address.* What is registered has to be a variable.
- *Where an object is finalized is not always where it is declared:* the object of a
  declare expression lives until the end of the enclosing statement.
- *Library-level objects are elaborated by the compiler*, so the program needs a list
  of them, by name. Positions differ from one compilation to the next. And the
  compiler must not finalize them, or start tasks, when it is run itself.
- *What a value refers to by number does not exist in the program.* Tasks and
  protected objects of library packages are created again when it starts, by going
  through the values (`Tasking.Recreate_Parts`).
- *A value can be there twice.* `T@Constraint` holds the parts of the object of
  which it only describes the discriminants. Whoever goes through all library-level
  objects has to leave it out.
- *The compiler contains its own types.* After a change of the components of a type
  in its sources, the old compiler program creates objects that are too small.
  Build it with the interpreter first (`a2xc.csh -i`).
- *Two operations can import one built-in* with different parameters, so each needs
  a routine entry of its own.
- *Tasks belong to a server as well as a frame.* So a block with a handler must be
  executed by the same server as the frame around it, once there are tasks
  (`Tasks_Are_Used`).
- *An object must not outlive the frame of its `Finalize`.* That was the case for
  allocated objects of local types. The interpreter hid it, because what was left
  of the frame was often still there.
- *A `Finalize` that fails replaces the exception* that is being propagated by `Program_Error`
  (RM 7.6.1 (19)). `Clean_Up` does this, or tells the interpreter's `Execute` to do it if that has not
  raised the exception of the program yet. In compiled code a failed check is an exception of the run-time, which `Raise_Failure_In_Program`
  turns into one of the program later; it asks `Finalization.Take_Failure` whether `Program_Error` has to replace it. An abort goes on as it was. If nobody handles the
  exception, both are reported.
