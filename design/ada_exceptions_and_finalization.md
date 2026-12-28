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
   dropped, and the original one goes on;
4. put back the current exception, and release the region.

The interpreter does this in `Execute`. A compiled frame has to do it itself.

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
- *Known bug:* `return F (X);` in a block with a handler, in a function that has a
  handler too. If `F` raises an exception, the caller gets `Program_Error`:
  `Prepare_To_Exit_Parallel_Op` comes before the expression is evaluated.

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
- *Tasks belong to a server as well as a frame.* A block with a handler can be
  executed by another server than the frame around it, in compiled code.
