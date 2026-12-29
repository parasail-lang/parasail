# Iterated components of arrays in strict Ada (RM 4.3.3)

Plan of 2026-12-27, for `[for X of C => F (X)]`, `(for I in 1 | 3 => I, ...)` and
`(for I in others => I)`. **Implemented on 2026-12-27; section 7 says what differs
from this plan.** The tests are in
`Tests_RM_4_3_3` of the ACATS_2Y repository: B433005 and C433009 to C433011, with
objectives 4.3.3-I1 to -I22 and problems I1 to I3.

## 1. What there is to build on

* `(for I in 1 .. N => V)` works, also with several associations, `others => V` and
  several dimensions. `Strict_Ada.Array_Aggregate` puts bounds, conversions and
  checks into the aggregate and leaves the rest to the engine, which evaluates V
  in a function for each component.
* `for I in A | B =>` is accepted by the grammar and is used in delta aggregates, where
  it becomes one assignment or loop for each choice. Elsewhere `Check_Iterated`
  reports "Not yet supported".
* `for I in others =>` is a syntax error; `for X of C =>` fails when it is resolved.
* `Expand_Loop` and the declare expressions with statements, as for delta
  aggregates.
* Several nonstatic choices in an array delta aggregate are allowed (4.3.3(17/6)) and
  work, as nothing checks choices.

## 2. Choices

`for I in A | B .. C => V` becomes one association for each choice, `for I in A .. A =>
V, for I in B .. C => V'`, with a copy V' of V. This is what the delta aggregates do.
V is translated once for each choice; that is no problem for the usual two or
three choices. The alternative, one association over the range that contains all of
them with a case expression as the value, evaluates more at run time.

`for I in others => V` cannot be split, as the remaining indexes are not a range. If
there is such an association, the whole aggregate becomes

    (for K@ in Low .. High =>
       (case K@ is when A | B .. C => V1, when others => V2))

with I replaced by a renaming of K@, or `(if K@ in Choices then V1 else V2)` if a choice is
not static (AI22-0120-1). Each expression is still evaluated once for each of
its components. The check that no choice is outside of `Low .. High` (4.3.3(29/3)) has
to be added, since the case expression hides it.

## 3. Iterators

By the RM the values are counted in a first iteration, and stored in a second one
(4.3.3(20.2/6) to (20.5/6)).

| | Alternative | For | Against |
|---|---|---|---|
| A | Two iterations: count, allocate, fill | That of the RM; no extra storage; the check of the length is explicit | Filters and iterable names are evaluated twice; components are initialized by default first |
| B | Collect in a growing vector, then copy | One iteration | Needs a container type for any component type inside the engine; twice the storage |
| C | Allocate for the length of the array or container, fill, then take a slice | One iteration without a filter | Wrong for general iterators, whose length is unknown |

Recommended: A, with C as an improvement if there is one association without a filter
over an array: then the length is `Y'Length`, and

    (for K@ in Low .. Low + Y'Length - 1 =>
       (declare X : T renames Y (Y'First + K@ - Low); begin V))

which needs neither counting nor default initialization. The RM permits this
(4.3.3(32/6)). It is the most frequent case.

The general form is

    (declare
        N@1 : Natural := 0;
        for X of C when F loop N@1 := N@1 + 1; end loop;
        A@1 : T (Low .. T_Index'Val (T_Index'Pos (Low) + N@1 - 1));   -- "calculated"
        P@1 : Natural := 0;
        for X of C when F loop
           if P@1 = N@1 then raise Constraint_Error; end if;
           A@1 (... P@1) := V;  P@1 := P@1 + 1;
        end loop;
        if P@1 /= N@1 then raise Constraint_Error; end if;
     begin A@1)

* With several associations there is one pair of loops for each.
* The range check of the high bound is that of the index type or subtype (I13).
* Components that are controlled are initialized, and finalized by the assignment. A
  program can count that. GNAT's behaviour is to be looked at.
* Components of a type with no default value (access types that exclude null, limited
  types) need a way to store without a preceding value. For limited components,
  only the form over an array can work. A message otherwise.

Whether `for X in Name =>` is a choice or an iterator is known only when `Name` is
resolved: a type, a value of the index type, or an iterator. The function that
`Expand_Loop` uses for this can be shared.

## 4. Rules to check

| Rule | Paragraph | Where |
|---|---|---|
| Iterators with nothing else | 4.3.3(17.1/6) | parser for `of`, semantics for `in` |
| No iterators in a multidimensional aggregate | 4.3.3(17.1/6) | `Array_Aggregate` |
| A nonstatic choice is the only one (but for `others`) | 4.3.3(17/6) | `Array_Aggregate` |
| No gaps or duplicates | 4.3.3(18/3) | `Array_Aggregate`, for static choices |
| No index parameter in a choice of a subaggregate | 4.3.3(19.1/6) | `Array_Aggregate` |
| The parameter is a constant | 4.3.3(34/5) | exists |

Today a2xi does not find a gap or duplicate, not even at run time: with N = 1,
`(for K in 1 .. N => K, for K in 3 .. 4 => K)` leaves a component without a value. These
checks are useful for ordinary aggregates as well.

## 5. Steps

1. Several choices; `others` with a parameter: C433009, C433011.
2. Arrays without a filter, by the length. Then the general form: C433010.
3. The rules: B433005.
4. Tests in `testsuite/Ada2Y/iterated_components`, the suites, the ACATS, compiled code, the
   notes.

Container aggregates (`rm_4_3_5_container_aggregates_plan.md`) use the same iterators, with
a call instead of the assignment, and no count. So this feature is best done first.

## 6. Questions for the review (both accepted)

* Is it acceptable that a filter or an iterable function is evaluated twice (as the RM
  says, and permits to avoid), or is alternative B worth it?
* Is default initialization of controlled components before they are assigned acceptable?

## 7. What was done, and learned

C433009, C433010 and C433011 pass, and a2xi finds 16 of the 18 errors of B433005.
The regression tests are `iterated_components` and `iterated_component_errors` in
`testsuite/Ada2Y`.

**Choices** (`Array_Aggregate`, `Add_Iterated`). No case expression was needed for
`others`: the engine already filled all components with "if the index is in one of the other
choices then null, else V", and then stored the other values. `for I in others`
does the same. (29/3) needs no check of its own: a choice outside of the bounds makes the array
longer, and the check of its length fails.

The index parameter was the parameter of the function that the engine calls for
each component, with the base type of the index. It is now a constant of the index
subtype, declared around the value. This adds about 15% to the time.

The operands of an aggregate with an iterated component are no longer analyzed before its
type is known, as `for I in A | B` means nothing without it. Each candidate type
gets a copy of them, as was the case for aggregates in brackets.

A null range as the only choice determines the bounds, so `"fill_range"` in
`lib/aaa.a2i` keeps them.

**Iterators** (`By_Iteration`). The general form is used for all of them, with two
differences from section 3:

* The array is made by the engine operation `"allocate"`, whose components have no value at
  all. So there is no default initialization, and components of types that exclude null
  or are limited are no problem.
* `"set_nth"` stores a component by its number, so no index is computed. It raises
  `Constraint_Error` if there are more values than were counted.

`Y'Length` replaces the counting loop for an array with one dimension, unless a function
call would be evaluated twice. The separate form for arrays in section 3 was
not needed.

A controlled value is stored by `"copy_to_nth"`, which adjusts the copy *inside* the call.
Adjusting the actual instead went wrong: it was finalized as a temporary at the end of the
statement, and again with the array.

**Rules.** `Check_Array_Choices` uses the sets of static values made for predicates, and works for
all array aggregates. As elsewhere, only what is certain is reported.

**Also corrected**

* `V := [2 => 1, others => 8]` had no bounds. `In_Parentheses` turns an aggregate in brackets
  into one in parentheses wherever the type is known to be an array.
* `for X of M loop` over an array with several dimensions. It is one loop over the number of
  the component, not nested ones, so that `exit` works. (GNAT leaves only the inner loop.)

**Left**

* The two lines of B433005: `K + 1` for an enumeration type is accepted, and a constant as an
  `in out` actual is reported only if there are no other errors. Both are older and are
  listed in `ada_2022_gaps.md`.
* A choice that contains a function call is evaluated again for `others`.
* Filling by a function takes about four times as long as a loop with assignments, and
  as the iterators. `allocate` and `set_nth` would do for choices as well.
* A string literal is accepted after `of`.
* Compiled code gives the same results (checked on 2026-12-28, when its finalization was done).

The full ACATS run at the end found four mistakes, which are fixed:

* `N => <>` for a discriminant put the box itself into the bounds of the other
  components, so the expansion never ended. The default value is used now, also
  if the discriminant is given by `others => <>`.
* `Unresolved_Copy` left the results of the first pass in `if` expressions. The
  default of a component of a variant then referred to the parameter of `@Init`.
  Literals with underscores were not taken as static, which hid the variant.
* Loops over the components of an array with convention Fortran have to vary the
  first index fastest. Only the aspect is supported, not `pragma Convention`.
* A loop over the result of a function that returns an array failed. The result is
  now a constant, as for containers. Its name depends on the position, since two
  such loops in one block were an error, also for containers.
