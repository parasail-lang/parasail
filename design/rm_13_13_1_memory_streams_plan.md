# Plan: Ada.Streams.Storage (RM 13.13.1)

Item 10 of `ada_2022_gaps.md`. Ada 2022 (AI12-0293-1) has streams in memory: the abstract type
`Ada.Streams.Storage.Storage_Stream_Type` with `Element_Count` and `Clear`, and two implementations,
`Storage.Unbounded.Stream_Type` and `Storage.Bounded.Stream_Type (Max_Elements)`.

Objectives and tests are in ACATS_2Y, `Tests_RM_13_13_1` (BDD1001, CDD1002 to CDD1004). GNAT 16.2.0 has
the packages; it passes all but the case of `Stream_Element_Offset'First` (see
`GNAT_Issues_Memory_Streams.md` there).

## What exists

* `Ada.Streams` with `Read`, `Write` and the operations `A2X_Put_Bytes` and `A2X_Get_Bytes`, by which the
  stream-oriented attributes call them. A program can already define a stream in memory by itself
  (`testsuite/Ada2Y/streams/memory_streams.ads`). So nothing has to be done for the attributes.
* `Default_Initial_Condition`, `Pre`, `Post` with `'Old`, declare expressions and raise expressions, which the
  specifications use. Contracts of library units are always checked.

## Prototype

I wrote the three packages, with all contracts of the RM, and tried them with the front end as it
is (4b7bffa). They were accepted without a change. CDD1002 and CDD1003 pass, and so does a comparison with
a simple model for 2400 pseudo-random operations. The contracts cost about 3% of the time.
CDD1004 and BDD1001 found two errors of the front end, see below.

## Design of the packages

* **Specifications** as in the RM, with all contracts, unlike our containers: they are cheap here, and
  the precondition of `Bounded.Write` is the only description of its check.
* **Unbounded** has a list of blocks of 1024 elements. One array that is replaced by a larger one, as in GNAT,
  would not do: the interpreter has a limit of 65533 components for an array (see "Found on the
  way"). With blocks, nothing has to be moved either; GNAT moves the rest of the elements in
  each `Read`, which takes quadratic time if a long stream is read in small pieces. The list is a
  component of a limited controlled type, which frees the blocks. The last block is kept when the
  stream becomes empty.
* **Bounded** has an array `(1 .. Max_Elements)` as a component, used as a ring, so there is neither an
  access value nor an allocation (Implementation Advice, 37/5), and nothing is moved. `Max_Elements` is
  limited to 65533 in the interpreter.
* `Read` computes `Num_Read + Item'First - 1` in this order. So it raises `Constraint_Error` for
  `Stream_Element_Offset'First` only if there is nothing to read (40/2).

## Changes of the front end

1. **Inherited nonblocking operations** (9.5 (29/5)). An operation that is nonblocking because of its package is
   not nonblocking any more when it is inherited by a type declared in a package without the aspect:

   ```ada
   package P with Nonblocking is
      type T is tagged null record;
      function Count (X : T) return Integer is (0);
   end P;
   package Q is
      type D is new P.T with null record;   --  Count of D "might block"
   end Q;
   ```

   With the aspect given for `Count` itself it works. This makes each extension of our stream types
   illegal, because the inherited default initial condition calls `Element_Count` (CDD1004). To change:
   `Allows_Blocking` in `psc-trees-semantics-globals.adb` has to ask the operation of the parent. An
   abstract or null operation is nonblocking if that of any ancestor is.

2. **Limited types** (7.5 (3/3 to 6.2/2)). `X := Y;` and `X = Y` are only rejected if the type is declared
   `limited private` itself. They are accepted for an extension of a limited type, such as each type derived
   from `Limited_Controlled` or `Root_Stream_Type`, and for a record with a limited component. For
   `Unbounded.Stream_Type` this is worse than a missing message, since two streams would then
   have the same blocks and free them twice (BDD1001). To change: `Is_Limited_Here` in
   `psc-trees-semantics-static.adb` also has to look at the ancestors, as `Is_Limited` in
   `Interface_Rules` does, and at the components, with the view that is visible at that place. The
   assignment and the predefined equality ask it. The initialization `Y : T := X;` (section 3 of
   `ada_2022_gaps.md`) can use the same function.

   This is the largest step, and useful without the streams. The risk is that a legal program is rejected,
   for example where a private type is limited outside, and not inside. ACATS has many tests of this
   (B74, C74, C39), so a sample with all of these is needed after the step.

3. **`E'Mod (Integer (X'Length))`** is not resolved, if E is a modular type and X an array; `E'Mod (X'Length)` and
   `E'Mod (I)` work. Programs with streams write such expressions often.

## Steps

One commit each. After each step: the tests of ACATS_2Y, Ada2Y, and a random sample of ACATS.

| Step | Contents | State |
|---|---|---|
| 1 | Inherited nonblocking operations | done; an abstract or null operation that is inherited from a parent that allows blocking and from a nonblocking interface is still said to block |
| 2 | Limited types: assignment, equality, initialization | done, see "What was found" |
| 3 | `'Mod` of a conversion | done; the operand counted as universal, since the first interpretation of a conversion is that of its operand |
| 4 | The three packages; tests in Ada2Y, `streams`: the model, a stream of more than 65533 elements, an extension | done |
| 5 | Compiled code for the packages, since the interpreter hid an error of the containers there; notes. The full ACATS waits for the end of the next major task | done; `storage_model`, `storage_streams` and `mod_conversions` compile with `-O2` and print the same as with the interpreter, and nothing had to be changed |

## What was found

* **Limited types.** The check covers assignment, `"="`, object declarations and return statements, also those of
  expression functions. ACATS B45207N, O, P, T, U and V pass now, and 13 other tests report more of their errors.
  `return X`, which the parser makes at the end of an extended return for a class-wide result, is no copy; the
  flag `Moves_Object` tells. The message says "limited type" now, not "limited private type".
  Still not checked (B750A01 to B750A07): a copy in parentheses, a qualified expression or a conversion, in
  an allocator, and as a component of an aggregate.
* **Copying.** The packages copy elements with loops. In the interpreter this takes about 60% of the time that
  assignments of slices take. So `Bounded` just steps through its ring.
* `Child (F).N` is rejected if F is a function without parameters that has a class-wide result; `Child (F (1)).N` works.
  Not corrected, see section 3 of `ada_2022_gaps.md`.

Steps 1 and 2 came first, so that the packages are never there without them.

## Found on the way, not part of this plan

* An array with more than 65533 components raises `Constraint_Error` ("Basic_Array::Create length ... too large").
  This also limits the containers `Vectors`: `Append` fails when the array would grow to 65536.
* `D : A (0 .. N - 1);` in a record with the discriminant N is accepted, though a discriminant has to
  appear alone in a constraint (3.8 (12)). ACATS B38003A and B38003B test this.
* The assignment of slices takes about twice the time of a loop: 34 µs for each component in a debug
  build, 4 µs in an optimized one. A slice as an `out` parameter takes three times as long as that.
  Reading and writing long arrays would profit from a copy of the whole slice at once.
