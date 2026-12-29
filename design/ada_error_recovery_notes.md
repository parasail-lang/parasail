# Notes on error recovery and tests for strict Ada

What was learned while carrying out `ada_error_recovery_plan.md`
(2026-12-26). The first part is about error recovery, the second about bugs that
writing ordinary programs brought to light.

## Results

`testsuite/Ada2Y/mutate.py` makes one typical mistake at a random place in a
correct program (a token left out, doubled, misspelled or replaced; an `end`,
`is` or `begin` missing) and looks at the messages. A result is *good* if there
is exactly one message and it is near the mistake.

| Programs | Good |
|----------|------|
| those in this repository (1026 trials) | 96% |
| ACATS programs | about 95% |

The kind that does worst is a missing `begin`: 15 to 17 of 20 are good, and it
varies with the sample. In the others the message was a few lines away from the
mistake, or the recovery chose another repair, such as adding parentheses, and
then had more to complain about.

## How it works

* `ada_strict_recovery.adb` reads all tokens first. It then runs the tables of
  the parser over them, without actions. If a token does not fit, it tries
  repairs, makes the best one in the list, and goes on. The real parser reads
  the repaired list, so it seldom sees an error.
* This is possible because ayacc's tables are ordinary arrays in a package. The
  nodes of the simulated stack are never changed, so a trial costs only its look
  ahead, and going back to an earlier token is free (`Before`).
* **Cost of a repair** = how unlikely it is + how soon the parse fails again
  (0 for 40 tokens, up to 12 for one token). The best total wins if it is at
  most 14. A repair that costs less than 9 can be *sure*: analysis goes on
  after it, but the program is not executed.
* **What makes a repair likely** is mostly layout. A missing `;` costs 2 at the
  end of a line and 7 inside one. A missing `if` after `end` costs 2 if the
  `end` is lined up with the `if`, and 5 if not.
* If nothing is good enough, the parser gets `error ;` for the declaration or
  statement, up to the next line that is not indented further. The part that was
  skipped is not analyzed.

### Lessons

* **Look backwards.** The mistake is often before the token where the parse
  stops: `procedure P;` followed by `begin` is only wrong at `begin`. Earlier
  places in the construct have to be tried too.
* **`end` needs its own checks.** The grammar accepts any name after `end`, and
  `end if;` closes the innermost `if` even if it was meant for another. Both are
  compared with the open constructs. An `end` that is legal but not lined up is
  remembered (`Odd_Ends`), and is the first suspect if there is an error later.
* **Indentation is only a hint.** Many correct ACATS programs have odd layout, so
  layout alone must never make a correct program fail.
* `else if` is legal Ada. Only a missing `end if;` shows that `elsif` was
  meant, and the message mentions both.
* Report in the order of the source. Repairs are not found in that order.
* Something missing belongs just after the previous token, not at the next one,
  which can be many lines on.

## Spelling

* `PSC.Spelling` counts letters added, dropped, changed, or swapped with a
  neighbour.
* A reserved word is only suggested if the identifier is not declared in the
  file, and the parse can go on with it.
* **An unknown name is reported once.** Later uses are left out. So are vague
  errors ("not resolved") that follow from it. The summary then says "there may
  be more after correcting the names".
* This hides real errors now and then. `-all-errors` turns it off. The ACATS
  runner uses it for B tests, where every line counts.
* Many lookups are expected to fail while a name is resolved, so names are not
  recorded while messages are being captured (`Messages.Is_Capturing`).
* If there is no similar name that is visible, the message says where one
  exists: in a package with no `use` clause, or in a unit with no `with` clause.

## What is not good yet

* **Type errors are reported in terms of the implementation.** For
  `N := "done";` with `N : Natural` the message is
  `use of !!2'"check_range" not resolved`, with several more lines. It should be
  something like `expected Natural, found a string`. The messages come from the
  shared resolution code, after range checks have been added. They would have to
  skip the hidden operations, and print names of types as in the source. This
  is now the weakest part of error reporting.
* Not all programs in which something is repaired get as far as code generation,
  so errors found there are reported only after the first ones are corrected.

## Bugs found by writing ordinary programs

The ACATS tests one feature at a time, in its own style. Programs in the style
of the ParaSail examples found bugs that 1500 passing tests had not. All of
these are fixed:

* Iterated components in aggregates of arrays, `(for I in 1 .. 5 => I * I)`,
  also mixed with others, and `[...]` for arrays.
* `Integer'Value ("abc")` returned a null value instead of raising
  `Constraint_Error`; the same for real and modular types.
* `Day'Image`, `Day'Succ` and so on as actual parameters of a generic unit, and
  as renamed functions.
* A controlled object with a discriminant constraint was finalized twice.
* A call through `T'Class (X)` inside an operation of `T` (redispatching) used
  the static type.
* Loops over an array of access values: `P.Op`, `P (3)` and `P.all (3)` with the
  loop parameter `P`.
* `X'Length'Image` and `T'Pos (X)'Image`.
* `Ada.Integer_Text_IO` and the similar units did not exist.

**Still wrong**, found the same way:

* Reading a component of a variant that does not exist returns null instead of
  raising `Constraint_Error`.
* `new A'(X)`, where `X` is a view of an object of a descendant of `A`, keeps
  the tag of the descendant. So do `Y : A := A (F)` for a function call `F`, and
  components that are copied in an aggregate.
* `new A'Class'(X)` is not accepted ("there is no attribute Class").
* `V.Append ((A, B))` with a record aggregate is ambiguous.
* Not supported: bounds that are not static in the declaration of an integer
  type, `return` in a task body, an instance of a generic inside its own body.
* An exception that ends a task is not mentioned anywhere. Names of
  predefined exceptions are printed like `STORAGE_ERROR`.
* Not reported: a nonabstract type that does not override an inherited abstract
  operation; a literal outside the range of a modular type; some ambiguous
  comparisons of string literals.
* Priorities have no effect.

## Regressions, and what they show

* **Storage_Error.** Endless recursion used to overflow the stack of the
  server, and whether the program survived depended on the sizes of the frames
  in the interpreter. A harmless change to `Execute` broke CB1010C. Strict Ada
  now raises `Storage_Error` when less than a megabyte is left
  (`Stack_Reserve`).
* **Messages that were kept back.** Sorting the messages about repairs also
  kept back those of the parser, which were then never shown. Two tests in
  `testsuite/Ada202x` found it, but none of the new ones, which all have
  mistakes that the repairs report.

* **Private `"="`.** Making private operations visible in their own package made
  them visible to clients too, which only the 2.6 version of C452001 noticed. It
  turned out that the 4.2 version wants the opposite for a record type, because
  Ada 2012 changed the rule. See "Equality" in `ada_rts_notes.md`.

## Tests

* `testsuite/Ada2Y/syntax_{tokens,blocks,spelling}` and `names` have programs
  with mistakes; `test.out` has the messages.
* The other directories have correct programs, by topic. Each was compared with
  GNAT, so `test.out` is what GNAT prints too, apart from the lines of the test
  script. `examples` runs `ada_examples`.
* To find errors that are missed or wrongly reported, small packages were
  generated, each with one declaration, in the visible part, the private part and
  a generic package, and the result was compared with GNAT's. For privacy and
  freezing this found much more than the ACATS did. But only the ACATS showed
  that correct programs were rejected, so run a large sample of the C tests too
  after adding a check.
* Tests must not depend on what the implementation defines: `Integer` has 64
  bits here and 32 in GNAT, and tasks have to be synchronized for a definite
  order of output.
