# The aspects Global and Global'Class in strict Ada (RM 6.1.2)

Plan of 2026-12-26. The text is that of the Ada 202Y AARM (Draft 5); the
feature was added by AI12-0079-3. "Progress" at the end says what has been done.

The checks are the tests `b612001` to `b612006` and `c612001` to `c612004`,
written in a separate session, with their objectives (6.1.2-1 to -40) and the
list of problems in the wording (G1 to G15). They are not in this repository.

At the start, `Global => null` was accepted and ignored, and every other form
was a syntax error. The aspect has no effect when a program runs, so all of
the work is in the parser and the semantic phase.

## 1. Parts

**Syntax.** `global_aspect_definition` starts with `in`, `out`, `null`,
`Unspecified`, or a parenthesis followed by `in` or `out`. No expression starts
with `in` or `out`, so the grammar can take these forms for any aspect without
a conflict. The SPARK form `Global => (Input => X)` stays an aggregate. It is
accepted and means Unspecified, which 43/5 permits.

**A set of variables.** For each of "may read" and "may update", a set is

* nothing, or everything (`all`);
* the synchronized variables, or not;
* a list of objects, each a declared object with a path of components
  (`Player.X`, `Free (2)`);
* a list of packages, each standing for what is declared in its private part,
  its body, and its private descendants;

together with a flag for Unspecified. The operations are "contains this
reference" and "is covered by", which must be decided for `all`,
`synchronized`, packages and names against each other. All of this is one new
package, `PSC.Trees.Semantics.Globals`, that knows nothing about the parser.

**The aspect of an entity** (13/5): its own; else that of the enclosing library
unit, if declared at library level; else Unspecified. A Pure library unit has
`null` by default. An operation of a protected unit has that of the unit (G12).
Predefined operators, enumeration literals and static functions have `null`.

**References in a body.** After a body is resolved, a walk over its tree finds

* reads and updates of objects declared outside the entity (assignments,
  parameters by mode, `'Access` by the kind of access type);
* calls, each with the aspect of what is called: `Global'Class` for a
  dispatching call, that of the access type for a call through an access value;
* `P'Access` and conversions to an access-to-subprogram type that has an
  aspect.

Precondition and postcondition belong to the subprogram too.

## 2. Which tree to walk

The trees are not those of the source any more: strict Ada is translated on
the way (copy-back blocks, tasking operations, hidden constants with `@` in
their names). Two choices were compared:

* The pass before code generation (`Pre_Cg`) already collects reads and
  updates for each operation (`PSC.Object_Access`), to find data races. But it
  keeps one position for each object, where an error is wanted at each
  reference; it uses what a called body *does* and not what its aspect *says*;
  and it does not run for a program with errors.
* A visitor of its own over the resolved trees, after the second pass.

**Decision: a visitor of its own**, borrowing from `Pre_Cg` the knowledge of
how to go through resolved calls and replaced trees. What the translation adds
is recognized by two rules: a hidden object (with `@`) is never an error by
itself, and an operation of `A2X` has an Unspecified aspect, so that a call of
it is ignored but its operands are looked at.

## 3. Rules to check

| Rule | Paragraph | Tests |
|---|---|---|
| A name denotes, statically, an object or package | 9 | B612001 |
| Which entities can have the aspect | 10, 14 | B612001, B612006 |
| Each mode once, each entity once | 30 | B612001 |
| References within the sets | 31 | B612002, B612003 |
| Calls within the sets; excluded calls | 31 to 37 | B612004 |
| `'Access` and conversions | 38 | B612005 |
| Overriding within `Global'Class` of each ancestor | 40 | B612006 |

**Excluded calls** (32 to 37): a call of a formal subprogram, or through a
parameter or formal object of an access-to-subprogram type, is not charged to
the subprogram that contains it but to its caller. So a call of an instance is
charged with its actual subprograms, and a call with `P'Access` as an argument
with the aspect of `P`.

**Where the wording is unclear**: an operation may use the components of its
own protected unit (G4); an anonymous access-to-subprogram type is Unspecified
unless it says otherwise (G2, I10), since the literal reading makes
ordinary calls of `Iterate` illegal; a constant only counts as a variable if
its type has a controlled part (the permission in 41/5, G3); a call of an
Unspecified subprogram is never reported (42/5 allows more).

## 4. Steps

Each step ends with its tests, the strict Ada tests, the notes, and a commit.

1. **Syntax and names**: every form is accepted for every kind of entity, and
   the aspect is kept in the tree. Errors in the aspect itself. C612001 to
   C612004 (which must run, and stay free of errors in the later steps) and
   B612001.
2. **References** by the bodies of subprograms, protected operations, entries
   and tasks. B612002, B612003.
3. **Calls**, assertions, and the default from the library unit. B612004.
4. **Access types** and conversions. B612005.
5. **Global'Class**: overriding and dispatching calls. B612006.
6. **The run-time library**: `Global` as in the RM where it can be true, once
   the checks have been seen to work.

## 5. Risks

* False errors are worse than missed ones: they would reject correct
  programs. Nothing is checked for an entity whose aspect is Unspecified,
  which is the default, so a program without `Global` cannot be affected,
  except through a `Pure` package. For those, the default `null` is used only
  where another entity asks for it (`'Access`), and their bodies are checked
  only if the aspect is given explicitly.
* The bodies of generic units are analyzed once as a sample and once for
  each instance. An error should be reported once.

## Progress

**Steps 1 to 5 are done** (2026-12-26). The rules are in
`semantics/psc-trees-semantics-globals.adb`; the parser makes the lists. All ten
tests in `Tests_RM_6_1_2` pass: for B612001 to B612006 every line marked as an
error is reported and no other, and C612001 to C612004 print "PASSED". Tests of
our own are in `testsuite/Ada2Y/global_aspects` and `global_errors`.

**Step 6 is done too**: the units of `lib/ada_rts` have the aspects of the AARM.
38 library units have `Global => in out synchronized` (or `null`) as their
default, and 213 operations have their own: 69 in `Ada.Text_IO`, 14 in the other
input-output packages, 9 in the random number packages, and 121 in the
containers. For example, a call of `Put_Line` or of `Ada.Calendar.Clock` from a
subprogram with `Global => null` is reported, and a call of `Length`,
`Element (Container, Index)` or `Ada.Strings.Fixed.Trim` is judged by what the RM
says of it. The rules added for this:

* `overriding in out File` (H.7): a call is an update of the actual parameter,
  although the mode of the parameter is `in`. In a declaration of the user,
  only a parameter can have such a mode.
* `Use_Formal` (H.7.1): only the formal subprograms that it names are charged to
  the caller. That the body uses no others is not checked. The aspect
  `Dispatching` is still ignored.
* The library itself is not checked (`Is_In_Library`), nor do its aspects turn
  the checks on. With `A2XI_CHECK_LIBRARY` in the environment it is; many bodies
  are then reported, since they call `Host_IO` or other operations with a larger
  set than the RM gives them.
* The default value of a parameter is evaluated by the caller, so what it
  refers to is reported at the call and not in the file of the declaration.

These follow from the RM, but can surprise:

* `Ints.Put (File, X)`, for an instance `Ints` of `Integer_IO`, reads the
  variables `Ints.Default_Width` and `Default_Base`. A caller whose aspect does
  not allow that has to pass `Width` and `Base`.
* The default `in out synchronized` applies to every operation without an aspect
  of its own. `Ada.Strings.Fixed.Trim` and `Ada.Calendar.Year` are therefore not
  allowed in a subprogram with `Global => null`.
* `Vectors.Element (C)`, with only a cursor, has `in all`.

Operations of ours that the RM does not have, such as `Empty_List` as a
function, have `null`. Units for wide strings get theirs from
`build/make_wide_strings.py`.

What was learned:

* Nothing is done unless the parser has seen one of the aspects
  (`Globals.Is_Used`), so other programs cannot be affected.
* A package within a subprogram has two sets of symbols: those of its
  declaration, and copies in the block that it is translated into. Names must be
  compared with `Same_Entity`. `Is_Local_Package_Region` recognizes the block.
* The region around a library subprogram is that of the library, which is not
  marked as strict Ada. Test the subprogram's own region. Because of this the
  body of a main program was at first not checked at all.
* A body can be found as if it were another declaration of the same
  subprogram, without its aspects. `Visit_Overridden` leaves bodies out now, for
  the loop rules (`Allows_Exit`) as well.
* A generic unit is analyzed first with a sample of each formal parameter.
  `Is_Generic_Formal` marks its formal subprograms, which `Is_Formal` does not.
  A call of one is not charged to the generic unit, but to the caller of the
  instance.
* The two mistakes above appeared only with a default for the whole package
  (`package P with Global => in out synchronized`). None of the ten tests has one
  together with overriding or a formal subprogram; `global_aspects/kinds.ads` has.

Results on 2026-12-26: ACATS 4.2 has 1608 passes of 2600, which was 1591 (nine of
them only when the computer is not busy with something else), and 432 B tests,
which was 431. Most new ones are the tests of child units (CA11*, CA13*).
All programs in `global_aspects` print the same when compiled.

After step 6 these numbers are the same. No correct program in `testsuite/Ada2Y`,
`testsuite/Ada202x` or `ada_examples` gets a new error, also when a unit with
the aspect is added so that the checks are on.

Bugs found on the way, not specific to these aspects, are listed in
`ada_rts_notes.md` ("Bugs found and fixed").
