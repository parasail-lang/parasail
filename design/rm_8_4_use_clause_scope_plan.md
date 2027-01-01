# The scope of use clauses (RM 8.4)

Status: plan, 2026-12-31. Not implemented. Item 23 of `ada_2022_gaps.md`, which the user moved to the front.

## 1. What is wrong

A use clause in a declarative part counts for the whole library unit. 23 small programs were compared with GNAT 16.2.0, and 12 differ:

| Case | GNAT | We |
|---|---|---|
| `use P` in one block and `use Q` in the next, both with a type `T` (also in two subprograms) | works | rejected, "ambiguous" |
| A generic unit with `use P` in it, instantiated as `G (X)` where `use Q` applies | `Q.X` | **`P.X`, without an error** |
| A name used before the clause, or after the block, subprogram or package with the clause | error | accepted |
| `use N`, where N has `use P` in its visible part: names of P | error | accepted |
| `use P, Q`, both with a variable X: the name X | error | `P.X` |
| `use Q` in a block within the scope of `use P`: the name X | error | `P.X` |
| `V = P.A` without `use type` or `use` (section 5) | error | accepted |

The reason: `Note_Local_Use` in `ada_strict.y` removes the clause from its place and adds it to the context clause of the unit. A name within the unit gets the
prefix `use@`, which is looked up from the place where a name is used. `Lookup_In_Used_Packages` in `psc-symbols.adb` takes the first package that has the name.

## 2. Design

A use clause belongs to a declarative region, and not to a range of source lines. Then everything that depends on regions follows: nested blocks, the body of a package,
children, subunits, and the copies of generic units.

* **Parser.** A use clause in a declarative part stays there, as a declaration of a new kind of tree, with the names in it. Those in the context clause of a library unit
  stay as they are, since their scope is the unit.
* **Analysis.** When the clause is reached, its names are resolved there, and the packages are added to the region (`Region.Uses`), with the position of the clause. The
  prefix `use@` and the search in other clauses (`Used_Package`) are no longer needed for local clauses.
* **Lookup.** If a name is not directly visible, the regions are searched from the inside to the outside, as in `Next_For_Lookup`, and the packages of all clauses that
  apply are collected. Within one region, `Use_Position` tells whether the clause comes before the name. The region of a package body leads to that of its declaration, and the region
  of a child to its parent.
* **Hiding** (8.4 (11)). If declarations from several packages are found and one is not overloadable, then none is visible. The message names the packages.
  Subprograms are combined, as today.
* `use type` and `use all type` are ignored, as today.

## 3. Steps

1. Objectives and tests: done. `ACATS_2Y/Tests_RM_8_4` has C840050 (12 kinds of scopes) and B840050 (12 errors); GNAT agrees with both.
2. Parser and tree; the clause is added to its region. Nothing else changes yet.
3. Lookup through the regions; remove the local clauses from the context clause.
4. Homographs that hide each other, with a message.
5. Subunits (`Note_Subunit_Context`), formal parts of generic units, and the hints in messages ("there is one in P, but no use clause for it").
6. Correct the units in `lib/ada_rts` and the tests in Ada2Y that only work because of the error, if any.
7. Ada2Y, samples of the ACATS, and at the end all of it, the six suites and compiled code.

## 4. Risks

* Correct programs could be rejected, if a name is looked up from another region than the one where it is written: trees made by the front end, default expressions, aspects that are
  evaluated at the end of a declarative part, and expanded generic units.
* The time for looking up a name, since this is done very often. The packages of a region can be kept in a list after they are collected.
* Only strict Ada is concerned. The other languages use the same table, so the six suites are needed.

## 5. Not included: operators and primitive operations

`V = P.A`, `X.C + 5` and `P (X)` are accepted without any use clause, since operations are also found through the types of the operands. This is another mechanism, which
ParaSail relies on. It never rejects a correct program, but it could be ambiguous where Ada is not. *Recommended:* leave it for a later step of its own, which
would report an error if the operation that was chosen is not visible.
