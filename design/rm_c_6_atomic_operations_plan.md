# Atomic operations in strict Ada (RM C.6.1 to C.6.5)

Plan of 2026-12-27, for `System.Atomic_Operations` and its children `Exchange`,
`Test_And_Set`, `Integer_Arithmetic` and `Modular_Arithmetic`. The tests are in
`Tests_RM_C_6` of the ACATS_2Y repository: BXC6004 and CXC6004 to CXC6008, with
objectives C.6.1-1 to C.6.5-8, and problems A1 to A4. "Progress" at the end says
what has been done.

## 1. What there is to build on

* `A2X.Core.Atomic` (`lib/aaa.a2i`) has these operations for a type of its own,
  a record with one component. Its builtins, `#atomic_exchange` and so on
  (`psc-interpreter-ada202x_builtins.adb`), expect the address of that record.
* The RM wants them for any `aliased` variable of an elementary type. Such an
  object takes a 64-bit word, and an `aliased in out` parameter is its address.
* The aspect `Atomic` is accepted. Every read and update of a word is indivisible
  in the interpreter and in compiled code.

## 2. Alternatives

**Protect each operation with a lock.** It would work for any type, but reads
and assignments of the object outside the package do not take the lock, and the
`Is_Lock_Free` of a spin lock would be False.

**A builtin for each operation**, about seven, with a second set for modular types
and with range checks made in Ada afterwards.

**One builtin, compare and exchange, and Ada for the rest.** For example

    function Atomic_Fetch_And_Add (...) return Atomic_Type is
       Old : aliased Atomic_Type := Item;
    begin
       while not Compare_And_Exchange (Item, Old, Old + Value) loop
          null;
       end loop;
       return Old;
    end;

The checks of `+` and of the subtype, and the wraparound of a modular type, are those of
the language, and Item keeps its value if a check fails (which is what Ada 2022
asks for; Ada 202Y is more liberal). The loop is executed again only if another
thread was faster, so it is lock-free.

The last is chosen. `Atomic_Exchange` gets a builtin too, since a spin lock should be
fast.

## 3. Work

1. Two builtins in `psc-interpreter-ada202x_builtins.adb`, `#atomic_object_exchange` and
   `#atomic_object_compare_and_exchange`. They take the address of a word, and use the same
   functions of GCC as the existing ones.
2. Five units in `lib/ada_rts`: `system-atomic_operations.ads`, and
   `system-atomic_operations-{exchange,test_and_set,integer_arithmetic,modular_arithmetic}`.
   Aspects `Pure` and `Nonblocking`, and `Global => in out Item` as in the RM for the others.
   `Test_And_Set_Flag` is `mod 2**8`, set to 1.
3. The rule that the actual type of an `Atomic` formal type must be atomic, C.6(12/5),
   if it is not checked yet.
4. Our own tests in `testsuite/Ada2Y/atomic_operations`, compared with GNAT; the
   suites; the ACATS; compiled code; the notes.

## 4. Risks

* An `aliased in out` parameter of an elementary type might be passed by copy if the
  actual is a component of a record or an array.
* A component of a packed or numeric array (`Basic_Array`) might take less than a word. Then
  the operation would destroy its neighbors: test D of CXC6004 finds that.
* The value of an access type may be a pointer into a storage region. Exchanging the
  word is only right if assigning it does not move or copy the designated object.

## Progress

2026-12-27: steps 1, 2 and 4 are done; step 3 is not, see below. CXC6004 to CXC6007
pass.

* The new value is computed as `Atomic_Type'(Old + Value)` before it is
  exchanged, since the parameters of an imported function are not checked against their
  range.
* CXC6008 fails test B: arithmetic is done in 64 bits, and going beyond a base range of
  32 bits is not detected. This is true of all signed arithmetic, not only here.
* BXC6004 misses 16 of its 17 errors. The kind of a formal type (`range <>` or
  `mod <>`) and its aspect `Atomic` are not compared with the actual type, and `aliased`
  is not required of an actual parameter. These gaps are general.
* Found on the way and corrected: `T'Base`, written directly as an actual of an
  instantiation, kept the constraint of T.
* Our own tests: `testsuite/Ada2Y/atomic_operations`; the output is the same as with
  GNAT.
* The six suites and the ACATS show no regression.
* Compiled code (`a2xc.csh`), 2026-12-27: CXC6004 to CXC6006 pass, and CXC6008 fails as in the
  interpreter. CXC6007 did not end, and `spin_lock` printed totals that were too small: a
  compiled program did not wait for its tasks before finalization was supported. A
  parallel loop with a spin lock and a counter gave exact totals (200,000 in each of
  five runs).
