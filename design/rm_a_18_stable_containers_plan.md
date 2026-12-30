# Plan: the packages Stable in containers, and Iterator_View (RM A.18, 5.5.1, 5.5.2)

Item 8 of `ada_2022_gaps.md`. Ada 2022 (AI12-0111-1) gives each container a nested package
`Stable` with a container type that cannot be tampered with. An object is either a view of an
ordinary container, given by the discriminant `Base`, or a container of its own, made by
`Copy` or a similar function. While a view exists, tampering with the elements of the ordinary
container raises `Program_Error`. The aspect `Iterator_View` of a container type names such a view
type; a loop `for E of C` then creates one view for the whole loop, instead of a mark for each
element.

Objectives and tests are in ACATS_2Y, `Tests_RM_A_18` (BXAI009, CXAI037 to CXAI041) and
`Tests_RM_5_5_2` (B551003, C552004). GNAT 16.2.0 has neither the packages nor the aspect, so there is
nothing to compare with, except a generic package written by hand (see "Prototype").

## What exists

* `ada-containers-{vectors,doubly_linked_lists,hashed_maps,ordered_maps,hashed_sets,ordered_sets,multiway_trees}`.
  The indefinite ones are renamings of these generic packages, and the bounded ones are made
  from them by `build/make_bounded_containers.py`.
* `Ada.Containers.Tampering` counts what prohibits tampering, in the data of the container. A `Mark`
  can prohibit tampering with elements (`With_Elements`).
* The table in `psc-ada_aspects.adb` knows `Iterator_View` as an aspect without effect.
* The strict parser declares the aspects `Default_Iterator` and `Iterator_Element` of T as `T@...`;
  `Expand_One_Loop` in `psc-trees-semantics-strict_ada.adb` expands loops over containers.

## Design of the packages

* **The type.** `type Vector (Base : not null access Vectors.Vector) is tagged limited private`, completed as
  an extension of `Limited_Controlled` with a `Tampering.Mark` and an access value `Owned`, which is
  null for a view. `Initialize` starts the mark on the data of `Base`; `Finalize` stops it (a new
  operation of `Mark`), and frees the container if it is owned.
* **Cursors.** `type Cursor is private`, completed as a record with a cursor of the enclosing package. This
  is legal before the completion of the outer `Cursor`, as long as nothing freezes the type. So
  `No_Element` cannot be completed as a constant in `Stable`; it is a function, as `Empty_Vector`
  already is in our packages.
* **Operations** call those of the enclosing package for `Container.Base.all`, which have all
  checks. The result is that of the RM: "The operations of this package are equivalent to those for
  ordinary vectors". Those with a parameter `Process` for a cursor need a local procedure.
* **References.** The types have an access discriminant, as in the RM. No mark is needed for
  them, since the view has one. That makes them cheaper than those of the enclosing package.
* **Iterators.** A stable iterator contains one of the enclosing package and passes all calls on,
  also those for chunks, so that parallel loops work.
* **Subprograms with only a cursor** are left out, apart from `Has_Element` (the RM includes those with a
  parameter or result of the container type). `Append_Child` and `Prepend_Child` are left out too, though
  they are missing in the list of the RM (problem Z1).
* **Generated.** Nearly everything follows from the specification of the enclosing package. A
  script `build/make_stable_containers.py` writes the nested packages into the sources, between two
  marked lines. It is run before `make_bounded_containers.py`.
* **Not included:** `Default_Initial_Condition`, `Stable_Properties` and the contracts of the RM, as in the
  rest of our containers.
* **A known deviation:** for indefinite elements, `Replace_Element`, `Swap`, `Reverse_Elements`, `Replace` and
  `Generic_Sorting` ought to be missing in `Stable` (A.18.11 (13/5) and similar). The indefinite containers
  are renamings, so they are there, and raise `Program_Error` by the usual check.

## Design of Iterator_View

* **Declaration.** `Iterator_View => T2` is recorded for T like `Iterator_Element`, but is not inherited, also
  not by `T'Class`.
* **Legality** (5.5.1 (9.1/5 to 9.4/5)): T is indexable; T2 is declared in the same compilation unit, is an
  iterable container type, and has one discriminant, an access discriminant that designates T.
  (9.5/5), "the default iterator subtypes ... statically match", is not checked: the containers of the RM
  break it (problem Y1).
* **Loops** (5.5.2 (12/6)). `for E of C` declares a view object of type `T2 (Base => C'Unchecked_Access)` in the block
  of the loop, and uses it as the container. It is finalized with the block. The loop parameter is
  a constant if C is one, although the view is a variable (problem Y2). The access value
  is made without the check for a constant, by the compiler.
* The same expansion serves quantified expressions, container aggregates and reductions, if they
  go through `Expand_One_Loop`; this is to be checked.
* **The containers** get `Iterator_View => Stable.Vector` and so on, as in the RM. The effect: tampering with elements
  is prohibited in the whole loop also between two uses of the element, and the loop does
  not start a mark for each element.

## Cost

Each instance of a container is compiled anew by the interpreter: 0.65 s for vectors in the debug
build. The new operations add to that. It is measured after step 1. If it is much, `Stable`
is left out of an instance in the interpreter when no unit outside the library names `Stable`.

## Prototype

A generic package written by hand with this structure (without the aspect) gives the same output with our
interpreter as with GNAT 16.2.0. So nothing is missing in the front end for the packages.

## Steps

| Step | Contents | State |
|------|----------|-------|
| 1 | `Tampering.Stop`; the script; `Vectors.Stable`; CXAI037; cost of an instance | |
| 2 | Lists, maps, sets and trees; CXAI038 to CXAI040 | |
| 3 | Bounded and indefinite containers; CXAI041, BXAI009 | |
| 4 | `Iterator_View` in the front end; B551003, C552004 | |
| 5 | The aspect in the containers; speed of loops; topics of Ada2Y; notes | |
| 6 | Checks at the end: all suites, full ACATS, compiled code | |

No question for the user is open: the plan has no choice that changes what programs do, except the
one about cost, which is only taken if the measurement calls for it.
