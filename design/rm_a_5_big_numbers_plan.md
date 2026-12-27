# Big numbers in strict Ada (RM A.5.5 to A.5.7)

Plan of 2026-12-27, for `Ada.Numerics.Big_Numbers`, `.Big_Integers` and `.Big_Reals`.
Reviewed on 2026-12-27; the decisions are in section 8, and what was done in section 9. The tests are in `Tests_RM_A_5` of
the ACATS_2Y repository: BXA5001 and CXA5017 to CXA5021, with objectives A.5.5-1,
A.5.6-1 to -26 and A.5.7-1 to -24, and problems N1 to N7.

The question is less how to write these packages than how many implementations of
integers of any size there should be. Requirements:

1. One set of algorithms, not several.
2. A program compiled with LLVM must not contain the algorithms twice.
3. The engine keeps `Univ_Integer` as one 64-bit word, which is part of its design.

**Recommendation in short:** build `Big_Integer` on `Univ_Integer`, and correct the two
weaknesses of `Univ_Integer` that this exposes: a table with room for only 32,767 large
values, and no way to free them.

## 1. The implementations there are

| | `PSC.Univ_Integers` with `PSC.Large_Integers` | GNAT's `Big_Integers` (`System.Generic_Bignums`) | `PSL::Core::Rational` |
|---|---|---|---|
| Where | `semantics/`, about 2,200 lines | GNAT's run-time library, about 2,000 lines | `lib/aaa.psi`, ParaSail |
| Value | A word; a large value is an index into a table without duplicates | A controlled object with a pointer to the heap | A pair of `Univ_Integer`, reduced |
| Digits | 31 bits | 32 bits | |
| Largest value | about 15,500 bits, 4,670 decimal digits | 6,400 bits, 1,926 decimal digits | |
| Freed | Never | When finalized | Never |
| Known errors | The 32,768th large value raises an exception | `mod` with a negative divisor, `To_String` with `Width`, literals with a base, and others (see the problems file) | `To_String` uses a float; a denominator 0 is allowed |

There is no fourth one in `lib/ada_rts`. `lib/aaa.a2i` has no `Rational`.

Measured with `-O2` on an Apple Silicon Mac (nanoseconds; the median of three runs, which
differ by less than 10%; the program is not in the repository):

| Operation | Ours | GNAT |
|---|---:|---:|
| `+` and `*` of values that fit in a word | 2 | 153 |
| `+`, 40 digits | 15 | 120 |
| `*`, 40 by 20 digits | 37 | 132 |
| `/`, 40 by 20 digits | 66 | 133 |
| `*`, 200 by 100 digits | 333 | 305 |
| `*`, 1000 by 500 digits | 7,080 | 4,788 |
| `/`, 1000 by 500 digits | 6,455 | 4,968 |
| Image, 1000 digits | 495,150 | 260,225 |
| `X * X mod M`, 127 bits, with the table | 506 | 478 |

The rows from 40 to 1000 digits are for `Large_Integers` alone, without the table.
Both use the same simple algorithms (schoolbook multiplication, Knuth's division). Ours is
far better for small values, which are the usual ones, and 30 to 90% slower for
values of 1000 digits. So speed is no reason to replace it.

## 2. Alternatives

### A. `Big_Integer` on `Univ_Integer`

    type Big_Integer is record
       Value : A2X.Core.Univ_Integer;   --  null: not valid
    end record;

Each operation is one operation of `Univ_Integer`. A strict Ada unit can already use that
type and its operators; this has been tried.

* One set of algorithms, in Ada, in the engine.
* The compiler calls the exported routines `_psc_univ_add_op` and so on, which a compiled
  program links from the run-time library anyway. **Nothing is added twice.**
* Small values are fast, `"="` compares words, and copying needs no finalization, so
  compiled code can use it now, although it does not support finalization yet.
* The limits of the table have to be removed (section 3).

### B. `Univ_Integers` on `Big_Integers`

(a) *On GNAT's package.* It would remove `Large_Integers` (about 1,000 lines). But the
engine still needs one word for each value, so the table stays, now with controlled objects
in it; the largest value would shrink from 4,670 to 1,926 digits; the errors of GNAT would
become ours; and the engine would need a GNAT with Ada 2022. Strict Ada programs would
still need their own `Big_Integers` with an interface to all this, since the units of GNAT are
not visible to them.

(b) *On our own package*, one source in `lib/ada_rts`, compiled by GNAT into the engine
and by our compiler into the run-time library. One source, but **two copies of the
object code** in a compiled program, unless the engine's copy is left out of programs
that have the other, which is hard to arrange since `Univ_Integer` is used everywhere.
It would also make the engine depend on finalization in our own compiler.

### C. A separate implementation in Ada in `lib/ada_rts`

Independent of the engine, and could be freed by finalization. It is a second
implementation with a second copy in each program, and slow in the interpreter, where
each digit costs several instructions. This is what we don't want.

### D. Arrays of digits in Ada, with the algorithms of the engine

`Big_Integer` is a controlled object with an array of digits, and calls
builtins on these arrays (`Variable_Length_Operations` works on arrays). There is one set of
algorithms and no table. But every small value is on the heap or needs a
variant, the engine needs a second interface, and nothing works in compiled code
before finalization does.

### Comparison

| | A | B(a) | B(b) | C | D |
|---|---|---|---|---|---|
| Sets of algorithms | 1 | 1 (GNAT's) | 1 source | 2 | 1 |
| Copies in a compiled program | 1 | 1 | 2 | 2 | 1 |
| Changes in the engine | Table | Large | Large | None | New builtins |
| Small values | Fast | Fast | Fast | Slow | Slow |
| Frees storage | Not without section 3 | For `Big_Integer` only | For `Big_Integer` only | Yes | Yes |
| Works in compiled code now | Yes | Partly | No | No | No |

**A is recommended.**

## 3. The table of large values

The high half of a word marks a large value, and the low half is an index into a table;
equal values have the same index. This is known only inside
`psc-univ_integers.adb`, so it can be changed there without touching the engine or the
compiler. RM A.5.6(25/5) says that no storage of a `Big_Integer` "shall be lost upon
assignment or scope exit"; the note 25.a/5 adds that this does not preclude "caching
or unique number tables". A table that only grows relies on that note.

**Step 1: more room.** An index has 32 bits, but `Large_Key` is `0 .. 2**15 - 1`, for a
single array. Replace it by an array of pointers to blocks that are allocated when needed
(for example 2\*\*15 blocks of 2\*\*16), so that no value is ever moved and reading needs no
lock. Values that are added are published after their block. This also removes a
limit for ParaSail programs. Test D of CXA5021 creates more than 100,000 values.

**Step 2: free what is not used.** A program that computes with large numbers for a long
time still grows without a bound. Possible ways:

| | How | Problem |
|---|---|---|
| 2a | Nothing: values are shared, and programs are small | A long computation runs out of storage. 100,000 values of 40 digits take some 10 MB |
| 2b | Count references, from `Big_Integer` as a controlled type | A word in a ParaSail object is not counted |
| 2c | Clear the table at a point where no value can be alive | There is no such point in general |

2b can work if the table knows which entries are *pinned*. A value that is made by any
other part of the engine is pinned forever, as today. The operations of `Big_Integer`
use their own entry points, which return a value whose count is one; `Adjust` and
`Finalize` count, and an entry with the count zero that is not pinned is freed and its
index is used again. If the engine asks for a value that has a count, it becomes
pinned. Everything happens under the lock of the table, and finding an entry has to
take the lock as well.

This costs a controlled type, with all its consequences for speed (small values must be
tested first) and for compiled code. **Recommended: step 1 now, step 2b only if a
real program needs it,** and after finalization works in compiled code. The
private part of `Big_Integers` is the only thing that would change.

**The largest value.** `Large_Integers` is instantiated for 500 digits of 31 bits. A.5.6 has no
limit; running out of storage is `Storage_Error`. A trial with an index of 0 .. 2000 ended
with a stack overflow for operands of 1,000 decimal digits; the cause has not been
examined. So a larger limit probably needs work in `Large_Integers`. Recommended: keep
the limit at first, and raise `Storage_Error` in `Big_Integers` when it is reached.

## 4. Big_Integers

* `Is_Valid` is False for the null value, which is the initial value of an object.
  Operations raise `Program_Error` for it, as `Valid_Big_Integer` requires.
* `Signed_Conversions` and `Unsigned_Conversions` use `'Pos` and `'Val`, through
  `Univ_Integer`.
* `From_String` accepts underscores, bases and exponents. `Univ_Integers.Value` does most of
  that; what it lacks is to be found with CXA5018.
* `To_String` with `Width` and `Base`: `Univ_Integers.Image` is decimal and has no such
  parameters. Other bases need repeated division in Ada, or a builtin.
* `Greatest_Common_Divisor` with the operators of `Univ_Integer`, or as a builtin if
  `Big_Reals` turns out to be slow.
* The aspects `Integer_Literal` and `Put_Image`: see section 6.

## 5. Big_Reals and Rational

A new package of the engine, `PSC.Rationals` (`semantics/psc-rationals.ad[sb]`), defines a
type `Rational` with a numerator and a denominator of type `Univ_Integer`, in lowest
terms. It is used by

* `Ada.Numerics.Big_Numbers.Big_Reals`,
* `PSL::Core::Rational` in `lib/aaa.psi`, which has the formulas in ParaSail today, and
* named numbers of type universal_real, for user-defined literals.

A denominator of zero stands for plus or minus infinity, as in `PSL::Core::Rational` today,
and is no error. `Big_Reals` tests for a zero divisor before it calls `PSC.Rationals`, and
raises `Constraint_Error`. The conversion to and from a string is exact, with
`Fore`, `Aft` and `Exp`; `PSL::Core::Rational`, which goes through a float today, gets it too.

The value 0/0, such as infinity minus infinity, is not a number. Today the division
by zero in `Reduce` raises an exception, and this stays so.

The interpreter and compiled code call the package through builtins. A fraction needs
two words, so each builtin has the numerators and denominators as parameters, and
two `out` parameters for the result.

`Float_Conversions` and `Fixed_Conversions` have to be exact: a float is a
mantissa times a power of two, so it goes through `Machine_Radix`, `Exponent` and
`Fraction`, not through a string.

## 6. What has to be there first

| | For |
|---|---|
| User-defined literals, `rm_4_2_1_user_defined_literals_plan.md` | `B := 1_000;`. All C-tests use them |
| Several names in `Real_Literal`: the function with two parameters | Named numbers for `Big_Real` |
| `Ada.Strings.Text_Buffers` and `Put_Image` | `B'Image`. Without them, `'Image` of these two types could be a special case that calls `To_String` |
| Subtype predicates | `Valid_Big_Integer`, `Big_Positive`, `Big_Natural` and `Valid_Big_Real` have a `Dynamic_Predicate`. Strict Ada never checks predicates today, so `P : Big_Positive := 0;` would be accepted. The operations can check their own operands; the rest needs predicates |
| `pragma Preelaborate`, `Global`, `Nonblocking` | exist |

## 7. Steps

1. `PSC.Rationals`, as far as named numbers need it, and user-defined literals.
2. The table (section 3, step 1), with a test in `semantics/test_univ_integers.adb`; all six
   suites. This is useful by itself.
3. `Big_Integers`: CXA5017, CXA5018, BXA5001.
4. The rest of `PSC.Rationals`; `Big_Reals`: CXA5019, CXA5020; `PSL::Core::Rational`.
5. Tasks, quantity and size: CXA5021.
6. Tests in `testsuite/Ada2Y/big_numbers`. GNAT's output cannot be trusted where it has
   the errors N1 to N7; there, Python's integers and fractions give the expected
   values.
7. Compiled code: `compiled.py`, and a look at the size of a program and at `nm` to
   confirm that there is only one copy.
8. The ACATS and the notes.

## 8. Decisions of the review, 2026-12-27

1. Alternative A: `Big_Integer` is built on `Univ_Integer`.
2. Large values are not freed at first (2a). Counting references (2b) may come later.
3. The largest value stays as it is, about 4,670 digits. `Storage_Error` is raised at
   the limit, not `Constraint_Error`.
4. The arithmetic of fractions is written once, in the new package `PSC.Rationals`; see
   section 5.
5. Predicates get a plan of their own, `rm_3_2_4_predicates_plan.md`. Big numbers are
   implemented without them, and the parts of the tests that need them may fail.
6. User-defined literals are implemented first.

## 9. Progress

Implemented on 2026-12-27: all steps of section 7.

* **The table** (`semantics/psc-univ_integers.adb`) holds 2\*\*31 values, in blocks of 2\*\*16
  that are allocated when needed. A value is looked up and added under one lock; before, the
  lookup had no lock, although another thread could be adding a value. This costs about
  30 ns for each large result. `GCD` and `Value` no longer leave their intermediate values
  in the table. A result beyond the limit raises `Storage_Error`.
* **`PSC.Rationals`** has the arithmetic, `Value`, `Image` with `Fore`, `Aft` and `Exp`, and the
  conversions to and from floating point, correctly rounded. The builtins are in
  `interpreter/psc-interpreter-rational_builtins.adb`. A result has two words, so it is
  returned in two `in out` parameters (`var` in ParaSail).
* **`PSL::Core::Rational`** calls the same builtins. What changed for its users: infinities
  can be compared; `"**"` accepts a negative exponent; `From_String` is exact;
  `Round_To_Int` rounds negative values to the nearest integer (it returned 0 for -3/5).
  `To_String` still goes through a float, so that `X | ""` prints what it did.
* **`Big_Integers` and `Big_Reals`** are in `lib/ada_rts`. A fixed point type is a multiple
  of its `'Small`, which the engine knows as a float only. `Rationals.Simplest` finds
  the fraction it stands for: a power of two, a decimal number with at most 12 digits,
  or the simplest fraction that rounds to it, such as 1/60.
* **`'Image`** uses the aspect `Image_Function`, which is specific to this implementation,
  until there is `Put_Image`.
* **Resolution.** `-2 .. 2` and `2 ** 100` became ambiguous where the operators of `Big_Integer`
  are visible, since the literals might be of that type. By 8.6(29) the operators of
  the universal types are preferred.

| Test | Result |
|---|---|
| CXA5017, CXA5020, CXA5021 | pass |
| CXA5018 | rejected, because `'Wide_Image` is missing for all types. Without that line, only the parts that need predicates fail (A.5.6-3, -4 and -24) |
| CXA5019 | only the part that needs predicates fails (A.5.7-21) |
| BXA5001 | 19 of 25 errors found. The others are missed for any private type: a range constraint, a number declaration, the actual for `type T is range <>`, a conversion to or from an integer, and a membership test with a range |

Random operations were compared with Python: 800 pairs of operands, and 17,430 conversions
and images of `PSC.Rationals`, without a difference.

**Compiled code** (step 7) gives the same results, and a program contains one copy of the
arithmetic, that of `PSC.Univ_Integers`. The compiler wrote real constants with 15 digits,
so `Long_Float'Last` was infinite and `From_Big_Real` failed; now it writes their bits.

Images and `From_String` of large numbers are slow in the interpreter, about 40 ms for 600
digits, because each character is copied by several instructions; the arithmetic is not.
