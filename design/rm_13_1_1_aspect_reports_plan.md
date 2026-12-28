# Plan: report aspects that are unknown or have no effect (RM 13.1.1)

Requested by the user on 2026-12-28. Today a2xi accepts any aspect, and nothing tells the
user that a contract is not checked or that a name is misspelled. The rules are in 13.1.1 of
the Ada 202Y AARM (Draft 5, April 2026); K.1 lists the language-defined aspects.

## 1. What the RM says

* 13.1.1(14/3): each aspect mark occurs once in a specification, and the aspect must be one
  that can be specified for the entity.
* 13.1.1(15/3): the definition can be omitted only for a boolean aspect.
* 13.1.1(17/5): language-defined aspects cannot be specified for renamings, generic formal
  parameters, bodies and stubs, with a few exceptions.
* 13.1.1(39/5): an unrecognized aspect can be ignored; then it has no effect.
* 13.12.1: with `No_Unrecognized_Aspects` it cannot be ignored. The restriction is only for
  the current compilation.

## 2. What was found

40 small programs, 2026-12-28. Besides the gaps in `ada_2022_gaps.md`, these have no effect:

* `Pre` and `Post` of entries and of protected subprograms;
* `No_Return`: neither a return statement nor reaching the end is reported;
* `Small`: values and `T'Small` are as if it had not been given;
* `Size` of an object as an aspect (`for X'Size use` does set the attribute), `Alignment`;
* `Address`, `Unchecked_Union`, `Storage_Pool`, `Bit_Order`, `Priority` and others.

`Import` of a function is accepted, and the call overflows the stack; of an object, it reads as
null. The *pragma* `Import` is rejected. A definition that is missing (`with Default_Value`) gives
a confusing message or none.

The parser drops the aspects at some places: before `is null`, `is abstract` or an expression,
where they are not allowed; for instances, formal objects, extended return statements.

## 3. Reports

| Case | Report |
|---|---|
| Name not known | Warning: aspect "Xyz" is not known, so it is ignored; did you mean ...? |
| The same with `pragma Restrictions (No_Unrecognized_Aspects)` | Error |
| Known, but not implemented for this entity | Warning: aspect "Xyz" of a protected subprogram has no effect yet |
| `Import` | Error "Not yet supported", like the pragma |
| Not allowed for this entity, twice in one specification, or without the definition it needs | Error |
| Aspects before `is null` and so on | Error |

Attribute definition clauses (`for T'Small use ...`) are treated in the same way.

No report where ignoring the aspect is permitted and cannot change the meaning of a correct
program: `Inline`, `Pack`, `Discard_Names`, `Volatile`, `Atomic`, `Independent` and their kin,
`Convention`, `Storage_Size` (it is a lower bound), `Elaborate_Body`, `Preelaborate`,
`Preelaborable_Initialization`, and the aspects of Annex E.

As the user decided for AIs (`ada_issue_status_plan.md`), the first warning of a run is followed by
a line that tells how to turn the warnings off: `-no-aspect-warnings`. Warnings do not change the
exit status. Files of the run-time library are not reported.

## 4. Implementation

`PSC.Ada_Aspects` (new, in `semantics/`) has a table with, for each aspect, the kinds of entity
for which it is allowed, those for which it has an effect, and whether it is harmless to ignore
it. The parser calls it at each place in the grammar where there can be aspects, as only the
grammar knows the kind of the entity. When a feature is implemented, its entry in the table is
changed.

Not reported: an aspect given again on the completion of a subprogram (18/5), since the parser
does not know that it is one; `'Class` for an entity that is not tagged (16/3); pragmas that are
not known or have no effect.

## 5. Steps

1. The package, unknown names, the restriction, the flag. Test BDC1004.
2. Aspects and clauses without effect; `Import`.
3. The errors: wrong entity, twice, no definition, wrong place. BD11001 as far as possible.

Regression tests: `testsuite/Ada2Y/aspect_warnings` and `aspect_errors`. The expected output of
other tests can get new warnings, each of which has to be looked at. After the last step, besides
a random sample: all ACATS tests that have an aspect specification or an attribute definition
clause, since these are the ones that could be rejected wrongly.
