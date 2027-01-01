# Plan: optional objects (AI22-0152-1)

Status: plan, for review. Nothing is implemented. Written 2027-01-01 from AI22-0152-1/12 (2026-12-24), which is a work
item: the ARG discusses it on February 10 and 11, 2027, and its wording can change.

Material in `ACATS_2Y/Tests_AI22-0152-1`: the objectives (`Optional_Objects_Objectives.txt`), 34 tests, and the open
problems P1 to P25 of the AI (`AI22-0152-1_Problems.md`). Numbers such as 3.2.2-4 are those of the objectives.

## 1. What the AI adds

* Every type has a null value. A subtype includes it or excludes it. `null or S` includes it, `not null S` excludes it.
  The first subtype of a type excludes it unless the definition starts with `null or`, except for access types.
* Objects of a subtype that includes null start as null. Equality, membership and assignment are allowed for null; any other
  predefined operation, and the selection of a component, raises `Constraint_Error`.
* Recursive types without pointers: `Left, Right : null or Tree;`.
* Private and formal types can say which they are. If an untagged one does not, it is *null indeterminate*.
* `null` is a literal of any type, no longer of universal_access.

## 2. What there is

The engine was built for this. ParaSail has `optional T`, and a value for null in every type:
`Word_Type'First` for what fits into a word, all ones (a NaN) for floating point, and a null of the region for large objects.
`Value_Is_Optional` of a type descriptor says whether null is a value of the type, and components of an optional
recursive type work in ParaSail. A tree copied by assignment is copied as a whole, as 3.2.1-4 asks.

In strict Ada this null is used for something else: *a variable without an initial value holds it*. What a small program
showed for such variables:

| Operation on a variable without a value | Today |
|---|---|
| `X + 1`, `abs X`, `not B`, `if B then`, `B and then C` | `Constraint_Error`, as the AI asks for null |
| `X < 3` | False, and no exception |
| `X'Image` | `NULL` |
| `R := X`, `R = X` | copied; equal if both have no value |
| `E'Pos (Z)`, `E` being an enumeration type | gives null |
| `case Z is` | takes `others` |
| `for I in 1 .. X` | no iterations |
| a component of a null array | its null is read, and no exception |

Two more facts matter:

* `type M is mod 2 ** 64` uses all bit patterns, among them 2**63, which is the null of the engine. So `null or M`
  cannot be represented for such a type. Signed types are safe: `Integer'First` is `-2**63 + 1`.
* The tests of ranges let null pass, as an uninitialized variable would fail otherwise.

## 3. Design

### 3.1 Which subtypes include null

`Null_Control_Of (Sym) return (Excludes, Includes, Indeterminate)` in a new child package
`PSC.Trees.Semantics.Strict_Ada.Optional_Objects`. It follows the subtype to its first declaration: an own null_control decides,
else the parent (3.2.2), else the kind of type. Null exclusions of access types use the flag
`Is_Not_Null` of a qualifier now; the same rules (3.2.2-3, 3.2.2-4) then hold for both.

`null or S` is a qualifier `Is_Optional` on the type, which sets `Value_Is_Optional` as in ParaSail. Nothing
has to be added to the type descriptors or the compiled code.

### 3.2 Checks for null

* *At the border.* Where a value of a subtype that includes null, or is indeterminate, goes to one that excludes it, the
  front end adds a call of `"check_not_null"`. This is the same place where `"check_range"` is added (assignment,
  initial value, parameter, result, component, conversion, qualified expression). `null or S` with a range gets a
  check that lets null pass.
* *At an operation.* The operand of a predefined operation gets the same check if its subtype may
  include null. Arithmetic does this in the engine already, so only the operations that give a wrong answer in the table of section 2
  need it: `<`, `'Pos` and others, conditions, `case`, ranges, `&`, components, slices.
* An operand of a subtype that excludes null costs nothing. Programs without the feature stay as fast as they are.

### 3.3 A variable without a value is not null

`X : Integer;` holds the null of the engine, and `X = null` is legal for it (P21). Then the result is True for
an invalid X, which 4.5.2 permits for an invalid value, but it would surprise. The front end can warn that the comparison
of an object that excludes null is always False, and give False. See question 3.

### 3.4 The literal null

`null` resolves to the expected type if that is a single type. For a call, 6.4.1 (after 3) keeps today's
programs working: an actual `null` only fits a parameter that is of an access type or includes null. In
`Strict_Ada` the literal has a type of its own that matches every access type. It will match the other types, too, with the
filter in the matching of actual parameters. Overload resolution is the risk here (step 2).

### 3.5 Operations that treat null on their own

| What | How |
|---|---|
| equality | `"=?"` of the engine compares null already; for records with a user-defined `"="` for a component see P7 |
| membership | `X in null`, `X in S`: a test for null first |
| `'Image`, `'Put_Image` | NULL, already printed |
| `'Value` | accepts null in any case, if the subtype includes it |
| predicates, invariants, `Default_Initial_Condition` | the call is left out for null |
| `Initialize`, `Adjust`, `Finalize` | not called for null; the engine leaves null out already |
| streams | a byte in front of the value tells whether it is null (P18: the AI is silent) |

### 3.6 Private and formal types

An indeterminate type needs checks that depend on the actual type. Instances are expanded, so there the answer is known; for
shared instances (`-share`) such a unit is not shared. `null or Element` for an actual that includes null has no effect
(P25, as the discussion of the AI wants).

## 4. Use of `PSC.Ada_Issues`

The table gets a line with the status `Proto`, since the AI is a work item; `build/make_ada_issues.py` keeps it up to date.

    --  Optional objects
    (U ("AI22-0152-1"), Proto, U ("an optional subtype, or null for a type other than an access type,")),

`Log_Use ("AI22-0152-1", Pos)` goes to:

| Use | Where | Position |
|---|---|---|
| a null_inclusion `null or`, anywhere | the parser, in the one rule for null_control | the word `null` |
| `not null` for a type that is no access type, or for a private type that says `is not null private` | the parser for the latter; the semantic phase for the former, as only it knows the type | the word `not` |
| `null` where the type is no access type: `X = null`, `P (null)` | the semantic phase, where the literal gets its type | the literal |
| a component of an incomplete or of its own type | none: it needs `null or`, which is reported | |
| `pragma Suppress (Null_Check)` | the parser | the name |

* `not null A`, where A is an access type, is Ada 2005 and must not be reported.
* A use is logged only after resolution has succeeded, or within a trial whose messages can be dropped; `Log_Use`
  takes part in `Begin_Trial`, so a rejected interpretation of an overloaded call gives no warning.

What the user sees by default, once per program:

    tree.adb:5:21: Warning: an optional subtype, or null for a type other than an access type, is not yet standard Ada
       (AI22-0152-1, status Proto)
    tree.adb:5:21: Info: the flag -allow-status proto turns off the warnings for features that have at least this status

With `-require-status arg`, or higher, each use is an error and the exit status is 1. A project that only wants
features that the ARG has approved can use AI22-0148-3 but not this AI. `-ai-status AI22-0152-1=LEVEL` overrides the table,
and the tests use it. Since the status is the lowest, the message could also say that the syntax may still change; that is a small addition to
`Report_Use` for everything that is `Proto`.

The editorial changes of the AI ("empty string" for "null string") are not uses.

## 5. Steps

1. **Syntax and classification.** null_control in subtype indications, type definitions, parameters, results, discriminants, renamings, private
   and formal types, tasks and protected types. `Null_Control_Of`, the rules of 3.2.2, the line in the table and the
   calls of `Log_Use`. Tests: B321001, B322001, B360003, B940012.
2. **The literal null.** Tests: B420002, C420002, B641005, and all B tests of the ACATS that have `null`, to find
   those that P20 is about.
3. **Objects.** Default values, and the check at the border. Tests: C322001, C331002, C340002, C460016.
4. **Operations.** Tests: C323001, C450002, C452007, C350002, C411001, C413008, C414001, C4A0001, B490005.
5. **Recursive types.** Components of the type itself, and of incomplete types. Tests: C321001, B3A1012.
6. **Private and formal types, conformance.** Tests: B730014, C730005, B631002, B851009, B392012, BC40005, BC50005, CC50002.
7. **Contracts and finalization.** Tests: C324007, C732003, C733001, C760016.
8. **The end.** Ada2Y tests of the warnings with each flag, all ACATS, the suites, compiled code, notes.

Steps 1 to 5 make a useful whole. It may be wise to wait with steps 6 and 7 for the ARG meeting, since most of the open problems are there.

## 6. Order, with AI22-0148-3

AI22-0148-3 comes first: it is approved, and optional arrays and records rely on objects whose size
can change. An object `X : null or String;` starts as null and has no bounds, so the first value cannot be compared with
anything. P19 asks whether it is constrained after that.

AI22-0164-4 ('Move) uses optional subtypes, and is not part of this plan.

## 7. Questions

1. **Start before the ARG meeting?** I recommend steps 1 to 5 now and the others after it. The status `Proto` warns the users.
2. **Modular types with 2**64 values.** I recommend an error for `null or M` that says that the implementation does not
   support it. Another representation of null would change the whole engine.
3. **`X = null` for an X that excludes null (P21).** I recommend to accept it, warn that it is always False, and make it so.
4. **Conditions and `case` with null (P6), slices (P4), `X'First` (P5).** I recommend `Constraint_Error` for all of them, as
   for an operator. For `case`, null is not covered by `others`.
5. **User-defined `"="` for components (P7).** I recommend to compare null first, and to call the function only for two values that are not null.
6. **Class-wide types (P11).** I recommend that `T'Class` includes null only if it is written `null or T'Class`, or if the
   first subtype of T includes null. A dispatching call with null raises `Constraint_Error`.
7. **Null discriminants (P10).** I recommend to accept them, and `Constraint_Error` where a null discriminant selects a variant.
8. **Null tasks and protected objects (P14).** I recommend to check the rules only, and to reject objects of such
   types as not implemented.
9. **`X : null or String` after its first value (P19).** I recommend not constrained, as for `X : String;` in AI22-0148-3.
