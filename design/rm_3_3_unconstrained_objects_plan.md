# Plan: unconstrained objects (AI22-0148-3)

Status: plan, revised after the answers of the user on 2027-01-01 (section 7). Being implemented since 2027-01-01; step 1 is done. Written from AI22-0148-3/04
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

*Who passes it.* Every call of an operation that has an `in out` or `out` parameter whose nominal subtype is an unconstrained composite one: an
array subtype without bounds, a subtype with discriminants but no constraint, or a class-wide subtype.

*The value* is that of `Constrained_Aspect` for the actual: True or False if it is known, and the caller's own
hidden parameter for a formal (`Of_Formal`), or what the mark of the object says (`Of_Object`, below).

*How it is passed* (decided by the user, 2027-01-01, in place of a word set before the call): each such formal has a hidden
parameter of its own, a Boolean, which is a real parameter in the profile. There is no state outside the call, and no packing of several
Booleans into a word. So nothing has to be saved for an entry call, for another thread, or when an exception comes between, and the
hidden parameter can be used in nested subprograms like any other.

*The two sides have to agree* on the parameters, which is to be checked for each kind of call in step 2:

* Overriding, a body and its declaration, and access-to-subprogram types need subtype conformance, so the nominal subtypes match statically, and both sides
  have the same hidden parameters.
* A renaming as a declaration and a formal subprogram need only mode conformance, so one side can have a constraint and the other none. The call has to
  follow the profile of the operation that is executed. So the code generator looks for the declaration of that operation, and no wrapper is needed.
* An inherited operation of a derived type has the profile of the parent's operation, also if the derived type has a constraint.
* Wrappers that the front end generates have to pass the parameter on. Entries carry it with the other parameters.
* Operations of the library in ParaSail syntax and imported ones have no hidden parameters.

*If the formal has a constraint*, it has no hidden parameter. If it has `Constrained => True`, its body does not look at the parameter.

*If the formal has `Constrained => False`*, a call is illegal if the actual is known to be constrained. Otherwise the body begins with a check
that the hidden parameter is False, and raises `Constraint_Error` (P13). This covers actuals that are formal parameters or dereferences, and calls in generic
bodies through a formal subprogram, with no work for the caller. The check comes before the declarations of the body, so that no handler of the body sees the exception.

*A dereference* mostly needs nothing at run time, since the aspect belongs to the access type (paragraph E). The exception is `Of_Object`:
by P12 of the problems, a general access type to a type like `Msg (Len : Small := 0)` can designate both an unconstrained variable and a
constrained object (one that is allocated, or declared with a constraint), and only the object tells which. GNAT takes all of them to be
constrained, which is an error (`GNAT_Issues_RM_3_10_2_General_Access_Unconstrained.md`).

So for these types alone, the object has a mark "constrained":

* Only nonlimited types with defaults for their discriminants have it. Others pay nothing.
* It is set by an allocator, and when a constrained object is passed to `'Access` or to an explicitly aliased formal parameter. Before this no access
  value can designate the object, so nothing has to be done in its declaration.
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

### Done

**Step 1** (2027-01-01). The new package `PSC.Trees.Semantics.Unconstrained` has the rules: `Is_Definite` (it replaces that of
`Strict_Ada`), `Has_Initial_Value`, the checks of variables, components, array types and allocators with the calls of `Log_Use`, and
`Constrained_Aspect`, as yet only with the values `Is_True` and `Is_False`. What was learned:

* `Obj_Decl.Tree` has a new flag `Starts_Empty`, since the front end replaces the missing initial value of a variable by a default, so an
  assignment could not tell any more that there was none.
* An assignment to an object whose aspect is `Is_False` leaves out `"slide_to"` and `T@Checked`; nothing else was needed for components, elements,
  and the element of a loop `for E of A`.
* Several violations of Ada 2022 were accepted silently and are errors now: a variable, component or allocator of a class-wide subtype, or one with
  unknown discriminants, without an initial value; `new String`; an array with such components for a definite formal type.
* `[]` for an unconstrained array had useless bounds. Now it has those of RM 4.3.3 (26.1/5), and raises `Constraint_Error` if the first value of the
  index subtype has no predecessor. An uninitialized `S : String;` is the same expression. For `type Level is range -3 .. 3` the exception is not raised,
  although `Level'Base'First` is -3 here: GNAT has a wider base range, and the value -4 can be represented.
* The engine keeps an array of two dimensions as an array of rows, so an empty one doesn't know the bounds of its rows. `X'First (2)` used to fail; now it
  takes the bounds of the subtype if there are any, else says that the rows are empty. For a function result such as `(1 .. 0 => (1 .. 5 => 0))` the length of
  the second dimension is therefore 0, not 5.
* `run_acats.py` runs B330001 and B32104A with `-require-status ada22`, since the AI allows some of their errors.
* No complaint is given within an instance: the generic unit itself is checked, and so are the actual types. The run-time library depends on this, as
  `Ada.Containers.Indefinite_Vectors` renames `Vectors`, whose body has an allocator `new Element_Type` in `Set_Length`.
* A formal object of mode `in out` is a variable without an initial value in the sample instance of its generic unit. The flag `Is_Generic_Formal` of
  `Obj_Decl.Tree` keeps it from being taken for an unconstrained one; whether it is constrained depends on the actual (step 5).
* The value of a generated conditional expression can be analyzed in another region than the one where it is used. `Conditional_Action` of the code generator
  went on with the wrong region after it, so that a function of a package with `return "";` failed. It restores the original region now.
* Not done, and not part of the AI: in an array aggregate with more than one association, a choice that is not static is an error (RM 4.3.3 (17)).
  `(X'First => '<', others => '-')` for an X that is not static is accepted silently.
* Not done either: a string literal is accepted as a prefix, as in `"abcd" (1 .. 2)`, which is not a name (RM 4.1 (2/5)).
* An index constraint with the name of a subtype, such as `C (Boolean)`, is kept as `T@Constraint`, not as `T@First_1`. Each test of whether an
  array is constrained has to look for both.
* C360003 fails only in Test D (tags, step 6), C331001 only in Test G (the aspect on a variable, step 3), B331001 only for
  `Constrained => True` (step 3).

### Step 2 in detail

It came out simpler than planned: the semantic phase does not know the hidden parameters at all, and the trees have no list of them.

* *Code generation* computes them from the declaration of the operation. `Unconstrained.Has_Hidden_Parameter (Op, Input)` says whether a formal
  has one; they follow the other inputs, in the order of their formals. The call, the body, and the descriptor of the operation all ask
  `Num_Hidden_Parameters`, so they agree by construction.
* `Declaration_Of` finds the declaration that counts: that of the operation executed, if the call names a renaming, an inherited operation of a derived
  type, or an instance.
* *Protected operations and entries* go through built-in operations of the library that copy `Count@` words of parameters. The code generator computes
  `Count@` with the hidden ones included (`Forwarded_Count`).
* *In the semantic phase* `X'Constrained` stays an attribute if the aspect is `Of_Formal` or `Of_Object`, and `Emit_Constrained` fetches the value.
  Otherwise it is a literal as before. An assignment to such an X uses `"slide_if"` for an array, and for discriminants
  `T@Checked`, which has a third parameter now that says whether to check.
* *The mark* of an object is the value `Constrained_Mark` in the field of the header for the index of a lock. An assignment keeps this
  field of the target, and a copy does not have it, which is just what is needed. `Mark_Constrained` and `Fetch_Constrained` are two more
  actions of `_psc_lifetime_op`, so that compiled code has them as well.

**Step 2** (2027-01-01) is done. Tests: `testsuite/Ada2Y/constrained_views`. GNAT 16.2 prints the same, but for variables that a value of a general
access type designates. What was learned:

* A view conversion as an actual for an `out` parameter is a copy, and this copy has to begin with the discriminants of the actual (RM 6.4.1 (14)).
  It had those of a default-initialized object, and assigning it back to a constrained object failed.
* A tagged object is always constrained (RM 3.7.2 (3/3)), also if it is limited and its discriminants have defaults. Step 3 has to look at this
  rule again for types with the aspect.
* The interpreter itself calls `Initialize`, `Adjust`, `Finalize`, and `Read` for the components of a record or array. It passes the hidden
  parameter, too: True, or for `Read` of a record whose discriminants have defaults, the mark.
* Known limit: in such a `Read` for a *component* with a constraint of its own, `Item'Constrained` is False, since the type descriptor of the enclosing
  type does not have the constraint. An assignment to Item can then give the component other discriminants. Before this step this was
  so for every call.
* Known limit: in `F (X).all := ...` the prefix is evaluated more than once if there is a check, as it was before for arrays.

**Step 3** (2027-01-01) is done: the aspect for variables, components, subtypes and types. Tests: `aspect_values` in
`testsuite/Ada2Y/unconstrained_objects`, `aspect_mistakes` in `unconstrained_object_errors`, and C330003, B330002, C331001, B331001.

* The value of the aspect is kept in the new field `Constrained_Aspect` of `Obj_Decl.Tree`. For a type or subtype `T` the parser declares a hidden
  constant `T@Is_Constrained` that has the field. `Check_Aspect` evaluates it, once per declaration, and requires a static value.
* `Of_Type` looks for the aspect of a subtype, and follows the parents up to one with a constraint. An aspect of the object itself comes first.
* `Is_Pinned` in `Object_Aspect` tells an object that is constrained by its value, not by its subtype, so that an assignment to it
  has to be checked. This is so for every type with the aspect, also tagged ones, which takes care of the open point in step 2.
* The component with `Constrained => True` needs no more: an assignment to the enclosing record does not look at the aspect of components.
* The parser builds the record of a protected unit from copies of the declarations of its components. They lost the aspect, and also the
  word `aliased`, so that `'Access` of an aliased component was an error since 2fa349d. Both are kept now.
* Known limit, older than this: if the full type of a private type with unknown discriminants is an unconstrained array type, then an assignment
  outside of the package does not check the length, and changes it. `T` looks definite there, and the client does not know about the bounds.

**Step 4** (2027-01-01) is done: access types. Tests: `access_types` in `unconstrained_objects`, `aspect_mistakes`, and C330004, B3A2019, B361001.

* `Of_Dereference` follows 3.3 (23.6): the aspect of the access type, of the designated subtype, or else the rules of Ada 2022, where the
  designated object of a general access type can have a mark (P12).
* `Check_Access` is called where an expression is resolved, since it needs the expected type. The type of `X'Access` is not known before. It compares the
  two aspects. For a formal parameter or a dereference that is only known at run time; there the call for `'Access` gets an `Access_Check`, a call of
  `"check_range"` for `X'Constrained` that the code generator puts before the evaluation of the operands. It raises `Constraint_Error`.
* There is no check if the designated type has discriminants with defaults and no aspect applies: a value of such a general access type can designate both
  kinds of objects.
* Nothing changes for programs without unconstrained objects. For those with them, a value of a plain `access all String` cannot
  designate an uninitialized `String` variable.
* An index or discriminant constraint for an access type whose designated objects are not constrained is an error (3.6.1 (5)).

**Step 5** (2027-01-01) is done: formal parameters and generic formal objects. Tests: `formal_aspects` in `unconstrained_objects`,
`formal_mistakes` in `unconstrained_object_errors`, and B641004, C641004 (with a new case for 6.4.1-9), BC40004, CC40002, C372001 (5).

* `Param_Decl.Tree` has the field `Constrained_Aspect`, too. In the body, the aspect decides: True or False. Without one the hidden
  parameter does, as before. The aspect of the nominal subtype of a formal counts like one on the formal.
* `Check_Call` compares the aspect of the formal with that of the actual, if both are known (6.4.1 (5.5)).
* For a formal with `Constrained => False` whose actual is only known at run time, the check is made *at the start of the called subprogram*, as it has the
  hidden parameter. It is the annotation `Entry_Check` of `Operation.Tree`, evaluated before the preconditions. It is a field of its own, since
  the preconditions of a body would conflict with those of its declaration. The caller gets the `Constraint_Error`, also that of an entry.
* `X'Constrained_Actual`, an internal attribute, is the hidden parameter of X, whatever aspect X has.
* *Generic formal objects.* The rules are checked in the instance. If the actual is itself a formal parameter without the aspect, then nothing is checked there:
  with True the instance treats it as constrained; with False the instance treats it like the actual, so that a wrong assignment raises `Constraint_Error`.
* The lambda expression that stands for the access value of an inherited or protected subprogram has parameters without a type until it is
  resolved. They have no hidden parameters yet.

**Step 6** (2027-01-01) is done: tags and accessibility. Tests: `tag_changes` and `component_levels` in `unconstrained_objects`,
`specific_assignment` in `class_wide_errors`, and C520001, C431005, C331003 (3.3.1-6), C433012 (4.3.3-1).

* *Tags.* The assignment to a class-wide object that is not constrained replaces the whole object: the old one is finalized, and the new one adjusted. A
  constrained one raises `Constraint_Error` if the tags differ, before anything is changed.
* *Levels.* A type descriptor has the field `Master_Level`, the level of the master that elaborated the type. The instruction for lifetimes has two new actions,
  `Check_Level` and `Check_Tag_Or_Level`. The checks are made for class-wide components, also of arrays, in aggregates, for default values, and in
  assignments to the component. Type descriptors are streamed, so the compiler program has to be rebuilt (see CLAUDE.md).
* An error was missing: the value assigned to a class-wide variable has to be class-wide (5.2 (5/3)).
* `(X, others => <>)` for a record with one remaining component was taken for `(X)`, a parenthesized expression, and was rejected.
* Not done: the checks of access discriminants (5.2-5, 5.2-6, 3.3.1-7; see P7), and the check of the tag of a function result, 6.5 (8), for
  which `Master_Level` is now there.

**Step 7** (2027-01-01) is done: renaming, `'Access`, and static matching. Tests: `part_mistakes` and `match_mistakes` in `unconstrained_object_errors`,
`formal_object_access` in `unconstrained_objects`, and B851008, B491001. ACATS B851005, B851006 and B851007 test the rule of Ada 2022.

* `Unconstrained.Check_Part` walks the name from the outside. It reports a part that depends on a discriminant, a part of an array, and a part that the root type
  does not have in a view conversion of a class-wide object, if the object around it is not known to be constrained; and for `'Access` a component with
  `Constrained => True` of a nonlimited variable (P11). So these rules of Ada 2022, which were not enforced at all, now are.
* A formal parameter of an array or class-wide type without the aspect counts as known to be constrained here, or `C : Character renames S (1)` would be
  illegal in existing programs. The AI leaves this open: see P17 of the problems.
* The aspect is compared between a declaration and its body, in overriding, in access-to-subprogram types, and for generic actuals (4.9.1 (2/5)); the actual for
  a formal array type cannot have `Constrained => False` unless the formal has it (P16). The aspect is not yet accepted *for* a formal type.
* `X'Access` for a formal object X without the aspect is checked at run time in the instance, as the generic unit does not know the actual object.
* Not done: 5.5.2 (6.1/6), which applies the rule to `for E of X.Comp` as well; and the recheck in the specification of an instance with an access type as actual (one line of B851007).

Found on the way, and corrected:

* A component whose bounds depend on a discriminant kept the bounds of its value in an aggregate: `(D => 2, S => Text (5 .. 6))` for `S : String (1 .. D)`. Now the
  value is converted, and its length checked. Test: `records/dependent_components`. GNAT has an error of its own there (`GNAT_Issues_RM_3_8_Component_Constraints.md`).
* A discriminant has to appear alone in the constraint of a component, and cannot constrain a scalar type (3.8 (12/3)). Test: `record_errors`.

**Step 8** (2027-01-02): the full ACATS with step 7 lost six tests that the samples had not contained. All of them pass again:

* C37312A, C38002A: the constraint of a component, copied into an aggregate for the conversion of its value (see step 7), has names that are not visible there, such as
  a generic formal type. They are now references to the declarations. A component of an access type is not converted. Test: `records/dependent_generic`.
* C46041A: the test for an empty array in `A'First (2)` uses the bounds of the array instead of its length, which fails for some types (section 4 of
  `ada_2022_gaps.md`).
* C52103G, C52103Q: `X (13 .. 12) := ""` for an array indexed by `Integer` raised an exception, as `Integer'First` has no predecessor. The bounds of the literal come
  from the target. A literal never raises this exception now, though 4.2 (11) wants it where there is no target. Test: `arrays/null_arrays`.
* CDD2001: a hidden parameter for a *controlling* formal of a tagged type with discriminants cannot work, since the operation can override one of a type without
  discriminants, and the caller does not know which one it calls. A formal parameter of a specific tagged type counts as constrained anyway, unless the
  aspect is specified, so it has no hidden parameter without the aspect. Test: `streams/stream_parameters`.

Two more errors were found by looking at the failures that are not on the lists:

* `O : Exception_Occurrence;` was rejected, since this subtype is class-wide in our library (topic `run_time_lib` of Ada202x). `Exception_Occurrence` and
  `Exception_Id` count as definite now. Test: `exceptions/occurrences`.
* C37208B, which never passed: an assignment to a renaming, or to a generic formal object, was not checked against the constraint of the object if the subtype
  in the renaming has none, and the discriminants have defaults. See `Unconstrained.Renames_Constrained`. Test: `records/renamed_constrained`.

With these corrections (e1ebdc5), the full ACATS, the six language suites and compiled code give only known failures; see section 6 of `ada_2022_gaps.md`.
The compiler program had to be built again (`a2xc.csh -i -O2 -b3`), since it contains the front end. This completes the plan.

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
9. P11, P13 and P16: the wording suggested in the problems file is implemented before the ARG has decided:
    * P11: reject the renaming of `X.Name (3)` and `X.Name'Access` if Name is a component with `Constrained => True` and X a
      nonlimited variable;
    * P13: the run-time check for an actual that is not known to be constrained (the user asked for a dynamic rule, 2027-01-01);
    * P16: an actual subtype with `Constrained => False` does not match a formal array type that says nothing.
10. Each nominally unconstrained `in out` or `out` formal has its own hidden parameter in the profile (3.2). This replaces the earlier answer, one word
    set just before the call, which is a global variable.

The user said on 2027-01-01 to go ahead with the steps.
