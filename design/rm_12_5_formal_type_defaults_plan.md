# Defaults of formal types in strict Ada (RM 12.5)

Item 11 of `ada_2022_gaps.md`. Plan of 2026-12-30, approved by the user the same day. All steps are done.

    generic
       type Count is range <> or use Natural;
       type Item is private;
    package Tallies is ...

    package T is new Tallies (Item => Character);   --  Count is Natural

The feature was added in Ada 2022 (AI12-0205-1). Today `or` is a syntax error.

| Tests | Today | With the prototype |
|---|---|---|
| ACATS 4.2 | none uses `or use` | |
| CC50003 (each kind of formal type) | syntax error | passes |
| CC50004 (visibility, dependence on other formals, formal packages) | syntax error | fails: formal packages, see 2.2 |
| BC50006 (legality), 32 errors | syntax errors | misses 30 |

The tests and 25 objectives are in `Tests_RM_12_5` of ACATS_2Y. GNAT 16.2.0 cannot compile CC50003 and CC50004 as
they are, but passes both if the three forms that it does not know are taken out. It misses 7 errors of BC50006. See
`GNAT_Issues_Formal_Type_Defaults.md` there.

## 1. What the rules say

* 12.5 (2.1/5, 2.2/5): `or use subtype_mark` stands after the definition and before the aspects, for all kinds of formal
  types, also incomplete ones.
* 12.3 (7/5, 10/5): the default is the actual type if none is given.
* 12.5 (7.1/5): the default must be allowed as the actual type. By 7.e/5 this is checked at the generic declaration. So
  a type from outside cannot be the default of a formal type that depends on another formal type; an earlier formal type
  can.
* The names in the default are those of the generic declaration, as for the default of a formal object.
* 12.7: in `with package R is new Recipes;` the types of `R` are the defaults, and the generic unit can rely on this.
  The formal types themselves are visible there only if they need not match (10/2).

## 2. What there is to build on

A prototype was made in a copy of the sources; it is not committed.

### 2.1 The default itself

`Type_Decl.Tree` gets a component `Default`, which the grammar sets. `Bind` in `psc-trees-semantics-instances.adb`
takes it if there is no actual, without the mark `!`, so that its names are looked up at the generic declaration. This is
all that is needed for instances: 25 kinds of defaults work.

In the grammar, `or use` must be optional without an empty rule in front of the aspects of a formal derived type. Otherwise
`type T is new Integer with Nonblocking;` is taken for the start of `with private`. Done this way, there are as many
conflicts as before (10). Step 1 needs a test for each kind of formal type with aspects.

### 2.2 Formal packages

A generic unit is analyzed with made-up types (`Sample_Of`), and those of a formal package are always new types. So
`N : Integer := R.Q;`, where `Q` is of a formal type with the default `Integer`, is rejected in the generic unit. If the
formal package has no actual part, `Expand_Spec` must use the defaults there; with `(<>)` or `others => <>` the types
stay made up. The two cases must be told apart by the parser, which drops `(<>)` today.

### 2.3 Actual types are hardly checked

`a2xi` does not compare an actual type with the formal type, whether it is a default or not. Of 24 instances with a wrong
actual type only 2 are rejected (an abstract type, and a type that is not an interface); GNAT rejects all 24. For example,
these are accepted:

    type T is range <>;                              --  Boolean
    type T is private;                               --  a limited type, or String
    type T is array (Positive range <>) of Integer;  --  String

An error shows up only if the generic unit uses something the type does not have, and then inside the instance. This gap
is much older than Ada 2022. Errors missed by the last full ACATS run, by group of tests:

| Tests | Subject | Tests with missed errors | Missed errors |
|---|---|---|---|
| BC32 | private types | 8 | 81 |
| BC33 | scalar types | 6 | 48 |
| BC34 | array types | 18 | 166 |
| BC35 | access types | 31 | 238 |
| BC50, BC51 | private, tagged and derived types | 19 | 129 |
| BC54 | access types | 10 | 119 |

The groups were counted by name, so some of these errors have other reasons.

Rule 7.1/5 needs the same comparison. A default can be checked like an actual type if the sample of the generic unit gets
a hidden declaration `subtype T@Default is D`, with a link to the formal type. `Check_Type` in
`psc-trees-semantics-interface_rules.adb` already follows this link in an instance, and tests for interfaces and abstract
types there. The formal types that T depends on are made-up types in the sample, which gives 7.e/5 without more work.

Most properties are available: `Is_Tagged`, `Is_Limited`, `Is_Definite`, `Is_Constrained`, `Is_Array`, `Is_Real`,
`Is_Modular`, `Is_Access_To_Subprogram`. What is new is the comparison of ordinary with decimal types, of component, index
and designated subtypes, and of discriminants.

## 3. Risks

* A wrong error for a legal instance is worse than a missed one. The run-time library and nearly every test have
  instances. When a property is not known, nothing is reported. After steps 4 and 5 all ACATS tests in C are run, not
  only a sample.
* Subtypes must match statically (12.5.3, 12.5.4). Where bounds are not known at compile time, nothing is reported.
* An instance within a generic unit gets made-up types as actuals. They need the same properties as formal types, for
  example "indefinite" for `(<>)`.
* Instances with a wrong type that were accepted, also in user programs, become errors.

## 4. Steps, one commit each

| Step | Contents | Done |
|---|---|---|
| 1 | Syntax, and the default in instances; tests in `Ada2Y` | done; `Ada2Y/formal_type_defaults` |
| 2 | Formal packages without an actual part | done; also defaults of other formal parameters, unless there is `(<>)` or `others => <>` |
| 3 | The default is checked at the generic declaration: its name, and what is checked for actuals today | done; the rules are in the new unit `PSC.Trees.Semantics.Actual_Types`; `T@Default` is a subtype in the sample of the unit, and nothing is reported again in an instance that uses the default |
| 4 | Matching, for defaults and actuals: private, tagged, derived, incomplete and scalar types (12.5.1, 12.5.2) | done, for all actual types; 30 more B tests of ACATS 4.2 pass. A missing actual is reported last, so that it does not hide other errors |
| 5 | Matching, for defaults and actuals: array and access types (12.5.3, 12.5.4) | done; BC50006 and 36 more B tests of ACATS 4.2 pass. The profile for an access-to-subprogram type must be *subtype* conformant (AI05-0288-1). `Is_Aliased` of the definition's tree tells `access all` and aliased components |
| 6 | Full ACATS, the six suites, compiled code; notes | done; no losses, 74 more tests of ACATS 4.2 pass than before (section 6 of `ada_2022_gaps.md`). If an actual type is missing, the others of that instance are not compared |

After steps 1 and 2 legal programs work. BC50006 passes after step 5.

## 5. Decisions of the user (2026-12-30)

The comparison is made for all actual types, not only for defaults (steps 4 and 5), and gives errors. All steps are to
be done.

## 6. Not covered

* An actual package is not compared with the actual part of the formal package (12.7 (6 to 8); BC53).
* The aspects of an actual type, such as `Atomic` (C.6).
* A constraint that is not static, or not understood, is not reported: real ranges (one case of BC51004), and an index
  constraint that is just the names of subtypes, `Matrix (Size2, Size2)`.
* Discriminants of the actual type that do not correspond to those of the ancestor, if their number is the same (12.5.1 (10)).
* For two constrained subtypes of a type with discriminants, the values are not compared.
