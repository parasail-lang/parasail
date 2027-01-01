# Plan: unconstrained objects (AI22-0148-3)

Status: plan, for review. Nothing is implemented. Written 2027-01-01 from AI22-0148-3/04 (2026-12-07, ARG Approved).

Material in `ACATS_2Y/Tests_AI22-0148-3`: the objectives (`Unconstrained_Objects_Objectives.txt`), 18 tests, and the
open problems P1 to P9 of the AI (`AI22-0148-3_Problems.md`). Numbers such as 3.3-B4 are those of the objectives.

## 1. What the AI adds

* An aspect `Constrained` for variables, components, subtypes, types, access types, `in out` and `out` parameters, and
  formal `in out` objects. If it is False, the bounds, discriminants or tag of the object can change by assignment.
* `S : String;` is allowed. S starts as an empty array, and is not constrained.
* Components can be of an indefinite subtype: an unconstrained array without more ado, other indefinite subtypes with a
  default expression. Such components are not constrained.
* Checks that go with this: accessibility of tags and access discriminants, `'Access`, renaming, static matching.

## 2. What there is

Found with small programs on 2027-01-01.

| Program | Today |
|---|---|
| `S : String;` and a component `Name : String;` | accepted without a message, which is an error in Ada 2022; S holds the null of the engine, and its use raises `Constraint_Error` |
| component `C : D := (1, "a");`, where D has no defaults for its discriminants | accepted; another value with other discriminants can be assigned |
| component `C : P'Class := ...` | accepted; an assignment with another tag fails: "tag check failed" |
| `with Constrained => False` | a warning that the aspect is not known |
| `X : D := (1, "a"); X := (2, "ab");` | `Constraint_Error`, right |
| the same through an `in out` parameter, for an actual that is constrained | **accepted, wrong in Ada 2022** (6.4.1 (16)) |
| the same for `P.all`, where P designates an allocated object | **accepted, wrong in Ada 2022** (4.8 (6)) |
| `X'Constrained` | computed from the subtype, so it is False for `in out` parameters and for `P.all` even if they are constrained |

The storage is no obstacle. Every array or record with an unknown size is an object of its own in a region, and an
assignment replaces it as a whole. What a constraint means is only a check in front of the assignment: `"slide_to"` for
arrays, `T@Matches` for discriminants, `Note_Tag` and `Check_Tag` for tags. So an object without a constraint is one
without that check, and without the sliding.

What is missing is to know, where the assignment is compiled, whether the object is constrained. For a variable or a
component this is known from the declaration. For a parameter or a dereference it is not.

## 3. Design

### 3.1 The view of an object

`Strict_Ada.Constrained_Aspect (Name) return Aspect_Value`, with the values `Is_True`, `Is_False` and `Of_Actual`, gives
the aspect of any name:

* a variable: its own aspect, else that of its subtype, else the defaults of 3.3 (paragraphs C and D);
* a component: its own, else that of its subtype, else False if the component subtype is unconstrained;
* `P.all`: that of the access type, else the three rules of paragraph E;
* a formal parameter or a generic `in out` formal object: its own, else `Of_Actual`;
* a renaming: that of the renamed object; a view conversion: that of its operand.

The hidden constant `T@Is_Constrained` records the aspect of a type or subtype, as the other hidden constants do for
bounds (`subtype_bounds.md`), so derived and renamed subtypes find it in the same way. An aspect for an object is kept
in the same manner, next to the object.

All users ask this function: assignment, `'Constrained`, `'Access`, renaming, the match of actual parameters, and the
predicate "known to be constrained" (3.3 (23.3)).

### 3.2 Parameters

If the formal parameter is of an unconstrained composite subtype, of mode `in out` or `out`, and does not specify
the aspect, whether it is constrained comes with the call. Three ways:

| | How | For and against |
|---|---|---|
| a | a hidden Boolean parameter | exact. But it changes the profile, which has to agree for overriding, access-to-subprogram types, formal subprograms and the compiled code |
| **b** | a mark in the object itself: a bit in the header of a large object | no change of profiles, and it works for `P.all` too. The bit has to be set when an object becomes the value of a constrained variable, and it must not be copied with a value |
| c | the caller checks after the call | wrong place of the exception, and the actual has been changed by then |

I recommend (b). The bit says "this storage belongs to a constrained object". Before an assignment to an object whose
aspect is `Of_Actual` the engine looks at the bit of the old value, and makes the check if it is set. The bit is set
by the call, not by the declaration: for an actual that is constrained the caller sets it before the call, and it stays. An
allocator sets it if its access type says so. An assignment that replaces the object keeps the bit of the old one.

A null of the engine has no header. It occurs only for an `out` parameter that has not been initialized, and then there are
no bounds or discriminants to compare with.

The header is one word, and all 64 bits are in use: size (16), region (16), type (16), lock (15), on stack (1). The mark has to be
taken from the lock index, which then has 14 bits, for up to 16383 protected objects and tasks in place of 32767. All
code that reads the header has to agree, including compiled code; step 2 starts by listing those places. If that turns
out to be too much, (a) remains, restricted to subprograms with such a parameter.

### 3.3 The implicit initial value of an array

`S : String;` gets `T@Default`, an empty array whose lower bounds are those of the index subtypes. `T'First - 1` can be
outside the base range. Then 3.3.1 can't be obeyed, and `Constraint_Error` is raised.

### 3.4 Without the feature

Today the front end accepts `S : String;` and components of type String silently, so the use of the AI has to be
*recognized* before it can be reported. That is the job of step 1. It is useful even if nothing else is done.

## 4. Use of `PSC.Ada_Issues`

The table gets one line. `build/make_ada_issues.py` then fills in the title and the status; at present it is `ARG`, since
the AI is ARG Approved.

    --  Easing the use of Unconstrained Objects
    (U ("AI22-0148-3"), ARG,
     U ("an unconstrained object, or the aspect Constrained,")),

`Log_Use ("AI22-0148-3", Pos)` is called at each place where the program is correct only because of the AI:

| Use | Where the call goes | Position |
|---|---|---|
| the aspect `Constrained` of anything | the parser, `ada_strict.y`, where it handles the aspect | the aspect |
| a variable of an unconstrained array subtype without initial value | semantic phase, `Obj_Decl_Action`, next to the test for discriminants (RM 3.3.1 (5/2)) | the subtype |
| a component of an indefinite subtype | the same, for a component | the subtype |
| an actual type that is definite only because of such a component | none: its declaration has been reported | |

What the user sees:

* By default, one warning for the first use in the program: `main.adb:3:8: Warning: an unconstrained object, or the
  aspect Constrained, is not yet standard Ada (AI22-0148-3, status ARG)`, followed by the line that names
  `-allow-status arg`, which turns it off. With `-all-ai-uses` every use is reported.
* With `-require-status ada2y` or `ada22` each of these is an error. The program is then rejected as
  Ada 2022 requires, which the front end does not do today.
* When WG9 approves the AI, only the table changes.

Uses in the run-time library are not reported, nor are those in a trial that is dropped; `Log_Use` sees to both.
Tests set the status with `-ai-status AI22-0148-3=arg`, so their output does not depend on the table.

The corrections to Ada 2022 in step 2 are not uses of the AI, and give no warning.

## 5. Steps

Each step ends with the tests that it makes pass, notes and a commit.

1. **Recognize the uses.** The line in the table, and the calls for variables and components. Then the values: an
   empty array for `S : String;` and for components. Variables and components without the aspect are not constrained
   if 3.3 D says so. Tests: C331001 (without D, F, G), C360003, B360002 (3.6-3, 3.6-4), B331001 (3.3.1-2).
2. **Constrained parameters and allocated objects, as in Ada 2022.** Section 3.2, with the bit or the hidden parameter.
   This corrects the two rows marked wrong in section 2, and `'Constrained`, independently of the AI.
   New tests for 6.4.1 (16), 4.8 (6) and 3.7.2 (3) if the ACATS has none that fail today.
3. **The aspect** for variables, subtypes, types and components, with its rules: `Constrained_Aspect`,
   `T@Is_Constrained`, and the rules where it can be given. Tests: B330002, C330003, B331001, C331001, C372001 (1 to 3).
4. **Access types.** Tests: C330004, B361001, B3A2019, C372001 (4).
5. **Parameters and formal objects.** Tests: B641004, C641004, BC40004, CC40002, C372001 (5).
6. **Tags.** Assignment to a class-wide object that is not constrained changes its tag. The accessibility checks in
   5.2 (10) and in record aggregates (4.3.1 (20)). Tests: C520001, C431005.
7. **Renaming and matching.** 8.5.1 (5/5) and 4.9.1 (2/5). Tests: B851008, B491001.
8. **The end.** Ada2Y tests of the warnings with each flag, all ACATS, the suites, compiled code, notes.

Step 2 is the risky one. Steps 1 and 3 give a user most of the AI.

## 6. Risks

* *Renamings and references into an object.* A renaming of a component, a loop `for E of S`, or a slice passed by
  reference may point into an object that an assignment replaces. The AI forbids the renamings (step 7), and makes the rest
  erroneous (3.7.2 (4), 6.4.1 (18)). The interpreter must not crash, though.
* *Finalization.* A component of a class-wide type that changes its tag has to be finalized by its old tag and adjusted by the new
  one. The assignment of class-wide objects does this by way of the type descriptor in the header; a test is needed.
* *B330001* of the ACATS expects errors in lines 240 and 246 that the AI takes away (P8). With
  `-require-status ada22` it must still pass. `run_acats.py` should give this flag for it.

## 7. Questions

1. **The mark in the header (b) or a hidden parameter (a)** for 3.2? I recommend (b), with a bit taken from the lock index.
2. **Static values (P3).** The AI does not say that the value of the aspect has to be static. I recommend to require a static
   expression, with an error that says so.
3. **`Constrained => True` for a component (P4)**, when the whole record is assigned. I recommend to make the check on the
   component, as if it were assigned on its own.
4. **`'Access` for an object with the aspect on its declaration (P5).** I recommend to compare with the aspect that applies
   to the object, wherever it comes from, since the purpose of the rule is that both views agree.
5. **Accessibility checks for default values (P1, 3.3.1-6, 3.3.1-7)** and for array aggregates (P2). I recommend to read
   "component subtype" in P1, and to leave out the check in array aggregates, which cannot fail.
6. **AI22-0164-4 (P9)** wants `Constrained => False` for limited objects, which this AI forbids. Nothing to do until the ARG has decided.
