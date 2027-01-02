# Plan: unconstrained objects (AI22-0148-3)

Status: plan, revised after the answers of the user on 2027-01-01 (section 7). Nothing is implemented. Written from AI22-0148-3/04
(2026-12-07, ARG Approved), with the corrections in the problems file.

Material in `ACATS_2Y/Tests_AI22-0148-3`: the objectives (`Unconstrained_Objects_Objectives.txt`), 18 tests, and the
problems P1 to P15 of the AI, with suggested wording (`AI22-0148-3_Problems.md`). Numbers such as 3.3-B4 are those of the objectives.

## 1. What the AI adds

* An aspect `Constrained` for variables, components, subtypes, types, access types, `in out` and `out` parameters, and
  formal `in out` objects. If it is False, the bounds, discriminants or tag of the object can change by assignment.
* `S : String;` is allowed. S starts as an empty array, and is not constrained.
* Components can be of an indefinite subtype. A record component needs a default expression unless it has an implicit initial
  value, as an unconstrained array has. An array can have any component subtype; if that is indefinite, so is the array
  subtype (P10). Such components are not constrained.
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
component this is known from the declaration, and for most dereferences from the access type. For a parameter it is not, nor for
a dereference of a general access type whose designated type has discriminants with defaults.

## 3. Design

### 3.1 The view of an object

`Strict_Ada.Constrained_Aspect (Name) return Aspect_Value`, with the values `Is_True`, `Is_False`, `Of_Actual` and `Of_Object`, gives
the aspect of any name:

* a variable: its own aspect, else that of its subtype, else the defaults of 3.3 (paragraphs C and D);
* a component: its own, else that of its subtype, else False if the component subtype is unconstrained;
* `P.all`: that of the access type, else the three rules of paragraph E. Its value is known at compile time, except for a general access
  type that says nothing and whose designated type is nonlimited and has discriminants with defaults: `Of_Object` (P12);
* a formal parameter or a generic `in out` formal object: its own, else `Of_Actual`;
* a renaming: that of the renamed object; a view conversion: that of its operand;
* anything with a constrained nominal subtype: True, also if the object itself is not constrained.

The value of the aspect has to be a static expression (P3); anything else is an error.

The hidden constant `T@Is_Constrained` records the aspect of a type or subtype, as the other hidden constants do for
bounds (`subtype_bounds.md`), so derived and renamed subtypes find it in the same way. An aspect for an object is kept
in the same manner, next to the object.

All users ask this function: assignment, `'Constrained`, `'Access`, renaming, the match of actual parameters, and the
predicate "known to be constrained" (3.3 (23.3)).

### 3.2 Parameters

Whether a formal parameter of mode `in out` or `out` is constrained depends on the *caller's view* of the actual, not on the
object. If an unconstrained X is passed to a formal F of a constrained subtype, and F is passed on to a formal G that
says nothing, then `G'Constrained` is True. GNAT does this, too. So a mark in the object would be wrong, and the information has
to come with the call, as a hidden parameter (decided by the user, 2027-01-01).

*Who passes it.* Every call of an operation that has an `in out` or `out` parameter whose type is composite and has an
unconstrained first subtype: an array type without bounds, a type with discriminants, or a class-wide type. Only the type decides,
so that the two sides agree for overriding and renamed operations, access-to-subprogram types, and formal subprograms, whose
subtypes and aspects can differ.

*The value* is that of `Constrained_Aspect` for the actual: True or False if it is known, and the caller's own
hidden parameter for a formal (`Of_Actual`). One Boolean for each such parameter.

*How it is passed.* Two ways, with the same meaning:

| | How | For and against |
|---|---|---|
| a1 | real parameters in the profile, added in the semantic phase | plain, but every place that builds or compares a profile has to know them: wrappers, operation maps, entries, imported operations |
| **a2** | one word with a bit for each parameter, set by an instruction just before the call, and read at the start of the body | no change of profiles. It is how `Note_Collection` tells `"new_object"` its collection. A call of an entry has to put the word into its queue element, since another thread executes the body |

I recommend (a2). Nothing may be executed between the instruction and the call, so it comes after the evaluation of the operands. A
body that needs the word copies it into a local variable first. It needs the word only if it assigns to
the parameter as a whole, uses `'Constrained`, or passes it on.

*If the formal has a constraint or `Constrained => True`*, its body does not look at the word.

*If the formal has `Constrained => False`*, a call is illegal if the actual is known to be constrained. Otherwise the body begins with a check
that the bit is False, and raises `Constraint_Error` (P13). This covers actuals that are formal parameters or dereferences, and calls in generic
bodies through a formal subprogram, with no work for the caller. The check comes before the declarations of the body, so that no handler of the body sees the exception.

*A dereference* mostly needs nothing at run time, since the aspect belongs to the access type (paragraph E). The exception is `Of_Object`:
by P12 of the problems, a general access type to a type like `Msg (Len : Small := 0)` can designate both an unconstrained variable and a
constrained object (one that is allocated, or declared with a constraint), and only the object tells which. GNAT takes all of them to be
constrained, which is an error (`GNAT_Issues_RM_3_10_2_General_Access_Unconstrained.md`).

So for these types alone, the object has a mark "constrained":

* Only nonlimited types with defaults for their discriminants have it. Others pay nothing.
* It is set by an allocator, and for an aliased variable or component with a constraint.
* An assignment replaces the object, and must keep the mark of the target, not copy that of the value.
* The check of an assignment to `P.all`, `P.all'Constrained`, and the hidden parameter for the actual `P.all` read it.

Where to put the mark is to be measured in step 2: a bit of the header (from the lock index), or a hidden component of the record. This mark doesn't replace
the hidden parameter: it describes the object, while the parameter describes the caller's view.

### 3.3 The implicit initial value of an array

`S : String;` gets `T@Default`, an empty array whose lower bounds are those of the index subtypes. `T'First - 1` can be
outside the base range. Then 3.3.1 can't be obeyed, and `Constraint_Error` is raised.

### 3.4 Components with `Constrained => True`

The check is made for an assignment to the component itself. An assignment to an enclosing object replaces all of it, and makes no
check (P4). This is what happens now if nothing is added: the check belongs to the assignment of the component, not to the type. Aggregates
and default values make no check either.

Such a component of a nonlimited variable is not *known to be constrained* (P11, a correction of 3.3 (23.3/3), on which 8.5.1 (5/5) relies), so neither a part of it can be renamed nor its
`'Access` be taken. I plan to enforce this, as the interpreter would use a reference into an object that is gone.

### 3.5 Arrays of an indefinite component subtype

`Is_Indefinite (Sym)` in `Strict_Ada` gets the definition of P10: an unconstrained array; an array whose component subtype is
indefinite and has no implicit initial value; unknown discriminants; discriminants without defaults and without a constraint. It calls itself for
arrays of arrays. Users: the initial value of a variable (3.3.1 (5/2)), an uninitialized allocator (4.8), a component without
a default (3.6 (10)), `<>` in an aggregate, and the actual type for a definite formal type (`psc-trees-semantics-actual_types.adb`).

So an array of String is definite, like a record with a String component (confirmed by the user).

Storage: a component of an array is a word, or a pointer to a large object in the same region, so elements of different sizes, or with
different tags, need nothing new. Assignment to an element of a class-wide subtype needs the code of step 6 for tags.

### 3.6 `'Access`

An aspect in the declaration of an object, a component or a parameter defines a new subtype, which is the nominal subtype of the entity, as a
constraint does. So static matching (4.9.1) compares it wherever it is needed: for `'Access`, overriding, subprogram bodies, and
access-to-subprogram types. If the subtypes match and are unconstrained, then both the view and the dereference have to be constrained by their
initial values, or neither (P5). So `S'Access` is illegal for `S : aliased String;` and an access type that says nothing. For an aliased formal parameter (`Of_Actual`) a run-time check compares the hidden parameter with the aspect
of the access type, and raises `Constraint_Error`, as for P13.

### 3.7 Without the feature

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
| a component of an indefinite subtype, of a record or an array | the same, for a component | the subtype |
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

1. **Recognize the uses.** The line in the table, and the calls for variables and components. `Is_Indefinite`, and the rules that use it.
   Then the values: an empty array for `S : String;` and for components. Variables and components without the aspect are not
   constrained if 3.3 D says so. Tests: C331001 (without D, F, G), C360003, B360002, B331001 (3.3.1-2).
2. **Hidden parameters, as in Ada 2022.** Section 3.2. This corrects the two rows marked wrong in section 2, and
   `'Constrained`, independently of the AI. First a search for tests of the ACATS that fail for this reason; new ones for what they leave out,
   among them 6.4.1-8: a constrained formal that is passed on. The mark for `Of_Object`, with
   general access types to a variable, to a variable with a constraint, and to an allocated object. Entries and protected operations included.
3. **The aspect** for variables, subtypes, types and components, static only: `Constrained_Aspect`,
   `T@Is_Constrained`, and the rules where it can be given. Components with True: 3.3-D3. Tests: B330002, C330003, B331001, C331001,
   C372001 (1 to 3).
4. **Access types.** Tests: C330004, B361001, B3A2019, C372001 (4), and `'Access` for an aspect on the object.
5. **Parameters and formal objects.** The check of P13, and `'Constrained` for arrays and class-wide types (3.7.2 (2)). Tests: B641004, C641004, BC40004, CC40002, C372001 (5).
6. **Tags.** Assignment to a class-wide object that is not constrained changes its tag. The component accessibility checks in
   5.2 (10), for default values (3.3.1 (13)), and in record and array aggregates. Tests: C520001, C431005, and new ones for
   3.3.1-6, 3.3.1-7 and 4.3.3-1.
7. **Renaming and matching.** 8.5.1 (5/5), 4.9.1 (2/5), P11 and P16. Tests: B851008, B491001.
8. **The end.** Ada2Y tests of the warnings with each flag, all ACATS, the suites, compiled code, notes.

The tests have to be corrected before the steps that they belong to: the array types of B360002 that become legal (step 1), and new cases for the objectives with a
note of 2027-01-01.

Step 2 is the risky one. Steps 1 and 3 give a user most of the AI.

## 6. Risks

* *Renamings and references into an object.* A renaming of a component, a loop `for E of S`, or a slice passed by
  reference may point into an object that an assignment replaces. The AI forbids the renamings (step 7), and makes the rest
  erroneous (3.7.2 (4), 6.4.1 (18)). The interpreter must not crash, though.
* *Finalization.* A component of a class-wide type that changes its tag has to be finalized by its old tag and adjusted by the new
  one. The assignment of class-wide objects does this by way of the type descriptor in the header; a test is needed.
* *B330001* of the ACATS expects errors in lines 240 and 246 that the AI takes away (P8). With
  `-require-status ada22` it must still pass. `run_acats.py` should give this flag for it.

## 7. Answers and questions

Answered by the user on 2027-01-01:

1. Parameters: a hidden parameter, not a mark in the object, since the caller's view counts (3.2).
2. The value of the aspect has to be static (P3).
3. `Constrained => True` for a component: no check if the enclosing object is assigned (P4, section 3.4).
4. `'Access`: the aspect that applies to the object counts, wherever it comes from (P5, section 3.6).
5. "Component subtype" in 3.3.1 (13/5) (P1). Arrays can have components of any subtype, and are then indefinite (P10, section 3.5). So the
   accessibility check in array aggregates can fail, and is made (P2).
6. Limited objects and AI22-0164-4 (P9): wait until the ARG has discussed the problems.
7. An array of String is definite: an array subtype is indefinite only if its component subtype has no implicit initial value (P10).
8. `P.all` for a general access type: as in Ada 2022 (P12, section 3.2).

Open:

9. **(a1) or (a2)** for the hidden parameter in 3.2? I recommend (a2), the word that is set just before the call.
10. **P11, P13 and P16**: implement the wording suggested in the problems file before the ARG has decided?
    * P11: reject the renaming of `X.Name (3)` and `X.Name'Access` if Name is a component with `Constrained => True` and X a
      nonlimited variable;
    * P13: the run-time check for an actual that is not known to be constrained (the user asked for a dynamic rule, 2027-01-01);
    * P16: an actual subtype with `Constrained => False` does not match a formal array type that says nothing.

    I recommend all three, as the alternative is a dangling reference.
