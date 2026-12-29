# Synchronized, task and protected interfaces (RM 3.9.4)

Item (D) of `ada_2022_gaps.md`. Plan of 2026-12-29, approved by the user the same day, with hidden primitives
for select and requeue (3.2), step 3 as part of the work, and the order of the steps as proposed.
**Done: steps 1 to 9.**

At the start the parser rejected a task or protected type with progenitors ("Not yet supported: synchronized
interface"). The kinds of interfaces were parsed, but not told apart. The rules are in RM 3.9.4, 7.3, 9.1,
9.4, 9.5 (aspect `Synchronization`), 9.5.4 (requeue), 9.7.2 to 9.7.4 (select) and 12.5.5.

Objectives and 13 new tests are in `Tests_RM_3_9_4` of ACATS_2Y. ACATS 4.2 has about 20 more
(section 5). GNAT 15 passes 5 of the 9 new C-tests, and three of the others without the constructs for
which it has defects. In the last one, C974015, it loses the value of an `out` parameter. See
`RM_3_9_4_Problems.md` there.

## 1. How tasks and protected types are represented now

The parser turns such a type T into a limited record. Each operation P becomes a procedure `T@Op@P`
whose first parameter is the object. `X.P (A)` is resolved by `Concurrent_Call`, which looks for
`T@Op@P`. There is no operation with the name P.

## 2. The idea: a wrapper for each operation

If T has progenitors, then

* the record of T is derived from them, like `type T is limited new I1 and I2 with record ...`;
* for each entry, protected procedure or function P that implements an inherited subprogram, a primitive
  operation P is declared, which calls `T@Op@P`:

  ```ada
  procedure P (Self@ : in out T; A : ...) is
  begin
     T@Op@P (Self@, A);
  end P;
  ```

Dispatching, membership tests, conversions, `T'Class`, formal types and private extensions then need
little that is new, since T is a tagged type like any other. A call `X.P (A)` with X of type T goes
directly to `T@Op@P` as before, so tasks and protected types without progenitors are not affected.

**This was tried** with a prototype of about 60 lines in the parser. C940017, C950001, C730006, C974015
and CC55001 pass with it. A program with a protected type, a task type, class-wide calls, access values
and timed calls prints the same as with GNAT. What was learned:

* The name of the wrapper must have the spelling of the user, not lower case like the hidden names.
* The wrapper is a body in the visible part. A separate declaration is an error in a library package.
* A synchronized interface must not be marked `Is_Concurrent`, which is for the concurrent types of
  ParaSail. The engine would want to lock the object for each call.

What the parser cannot know, since the interface can be in another package, is left to the semantic
phase:

* whether P implements an inherited subprogram at all. If not, there must be no wrapper, since
  `Extra (X)` is illegal for a protected procedure `Extra` that implements nothing;
* whether the first parameter of the inherited subprogram is an access parameter. The wrapper then
  needs one too, and calls `T@Op@P (Self@.all, A)`.

## 3. Select statements and requeue

### 3.1 An error found on the way

```ada
select
   T.E (F (X));      -- F calls an entry of another task
else
   ...
end select;
```

`Begin_Conditional_Call` and `Begin_Timed_Call` set a mode in the task, and the next entry call uses it.
If the evaluation of a parameter calls an entry, then that call becomes conditional, and `T.E` waits.
A program with this error can hang. It has nothing to do with interfaces, but they add a second case: if
the operation is an ordinary procedure, then the call is an ordinary call by RM 9.7.2, so entry calls
within that procedure must wait too. C972001 C4 fails for this reason.

### 3.2 Solution

The mode becomes a parameter. For each entry E there is a further hidden procedure

```ada
procedure T@Select@E (Self@; Wait@ : Duration; Family@ ...; A : ...);
--  There is a special value of Wait@ for a conditional call
```

which sets the mode just before the call, when the parameters have been evaluated. The parser marks the
call in the select statement, and `Concurrent_Call` finds `T@Select@E`, as it finds `T@Requeue@E` today.

For a call through an interface, the primitive procedures P of a **limited interface** get hidden
primitives:

| Hidden primitive | Body for the interface | Overridden by a type with an entry P |
|---|---|---|
| `Select@P (S; Wait@; A ...)` | a dispatching call of P, then "call completed" | `T@Select@P` |
| `Requeue@P (S; With_Abort@)`, only if `Synchronization` is `By_Entry` | raises `Program_Error` | `T@Requeue@P` |

A type that implements P by a protected procedure or by an ordinary one inherits the body for the
interface, and so the call is an ordinary call, as the RM says. This works today if such operations are
written by hand. Asynchronous selects need no change; C974015 passes with the prototype.

*Alternative:* keep the mode in the task, and clear it at the start of every procedure that overrides one
of a limited interface. This needs no hidden primitives. But the parameters must still be evaluated
before the mode is set, and all these procedures get a call that is rarely needed. I prefer the first.

*Cost of the first:* one more operation for each procedure in the tables of limited interfaces and of the
types derived from them. Other types are not affected.

## 4. Attributes and abort

`X'Callable`, `X'Terminated`, `X'Identity` and `abort X` need the number of the task (component `Id@`).
A task interface without a task interface among its ancestors gets a hidden primitive function that
returns the number, and task types override it. It is called if the prefix is of the class of a task
interface.

## 5. Steps

Each step ends with a commit, after Ada2Y, the new tests and a sample of ACATS.

| Step | Contents | Tests that should pass then |
|---|---|---|
| 1 | The mode of timed and conditional calls as a parameter (3.1), for direct calls | the parts of C972001 and C973001 about parameters |
| 2 | Progenitors, and wrappers for entries, protected procedures and functions; also for access parameters and overloaded subprograms, single tasks and single protected objects | C940017, C950001, C730006, C974015, CC55001 |
| 3 | Two older gaps with interfaces (section 6) | C394004, C940018 |
| 4 | Select statements with calls through an interface | C972001, C973001 |
| 5 | Aspect `Synchronization`, with inheritance, and requeue through an interface | C954027, C954028 |
| 6 | Callable, Terminated, Identity and abort for task interfaces | C394001, C910004, CXC7005 |
| 7 | Legality: what can be derived from which kind of interface; partial views; formal interfaces | B394A01 to B394A05, B730018, BC55002 |
| 8 | Legality: overriding indicators, mode of the first parameter, conformance, missing implementations, subprograms both implemented and overridden, `Synchronization`, targets of requeue and of select | B940008 to B940011, B950002, B952005, B954006, B972001 |
| 9 | Check that existing features work with these interfaces: Global, Nonblocking and conflict checks for calls through them, `-share all`, images. No new feature. Ada2Y tests; compiled code; full ACATS; notes | |

Steps 1 to 6 make correct programs work. Steps 7 and 8 are for illegal programs, which until then are
accepted, or get messages that do not name the rule.

## 6. Older gaps that these tests need

* If an interface has two progenitors, the operations of the second one are not found in a call through
  the class of this interface, or of a private extension of it: `X.Op_Of_B` after
  `type C is limited interface and A and B;`.
* An operation whose controlling parameter is an access parameter, `procedure P (X : access T)`, is not a
  primitive operation for us, not even for ordinary tagged types (3.9.2). It cannot be called with a prefix, a
  derived type does not inherit or override it, and there are no dispatching calls. The first
  version of this plan had only the prefix. This is the larger part of step 3, and needs a design first.

C394002 and C394003 ("use of Q not resolved") are to be looked at in step 3. Their cause is not known yet.

## 7. Not in this plan

* Entries renamed as procedures, and `'Access` of protected operations.
* Overloaded entries. Overloaded protected procedures work.
* Entry families cannot implement a subprogram, so they need nothing.

* The name of an entry without a prefix, `E (X);` within the body of its own task, is not visible.

## 8. Notes on the steps

### Step 7 (2026-12-29)

* `Module.Tree` has a component `Category`, which says how a type is declared (kind of interface, kind of extension,
  task type and so on). `Module_Type` in the parser sets it.
* The rules are in a new package, `PSC.Trees.Semantics.Interface_Rules`, called at the end of the second pass of each
  type declaration. `Type_Decl.Tree` has two new components for it: `Partial_View` (as in the branch `stt/work`; keep one
  of them when the branches are merged) and `Formal`, the declaration of the formal type if this one gives the
  actual type of an instance.
* A name can denote an outer type at that point of the source although a type with the same name follows; see
  `Type_Named`.
* A parent or progenitor that is not tagged (`type T is interface and Integer`) stopped the analysis with "Module not
  found". It is now reported as "not an interface" or "not a tagged type", and the analysis goes on.
* The rules of 3.9.3 (8) are included, for objects, components, aggregates, allocators, function results, formal objects
  and targets of assignments, and the rule that an actual type cannot be abstract if the formal type is not. So is the rule
  that a primitive subprogram of an interface must be abstract or null.
* An abstract private type whose full type is not abstract counts as not abstract (4 lines of B393012), since the full
  view is all that is known here. `stt/work` has the partial views.
* All of B394A02 to B394A05, B394001, B393009, B393013, B730008, B730009, B730018, B732001, B732C01, B732C02 and BC55002
  passes. B394A01 lacks two lines, which use names that F394A00 does not declare.

### Step 8 (2026-12-29)

* The parser keeps `overriding` and `not overriding` in the component `Indicator` of `Operation.Tree`. For an entry or
  protected subprogram it is in the operation `<Unit>@Op@<name>`.
* `Interface_Rules` compares profiles with `Compare_Profiles`. The result is one of `Different`, `Not_Known`,
  `Type_Conformant` and `Subtype_Conformant`. No error is given for `Not_Known`, such as access-to-subprogram types.
  Constraints of composite subtypes and null exclusions are not compared (11 of 12 lines of B392003).
* Checked now: overriding indicators (8.3.1); modes and subtypes of overriding (3.9.2 (10)) and implementing (9.1, 9.4)
  subprograms; the first parameter of what a protected subprogram implements (9.4 (11)); subprograms declared outside of a
  unit that hide its operations; `Synchronization` (9.5), also that it is only for synchronized tagged types.
* Added, since B940011 needs it: a nonabstract type must override the abstract subprograms that it inherits, and
  a nonnull extension must override functions with a controlling result (3.9.3 (4-6)). Until now nothing was reported.
* Only subprograms in the same package specification as the type are primitive for this. That excludes formal types: a function
  in a generic package that returns the formal type is not inherited by an extension of it (CC50A01, CC51007).
* The target of a requeue statement was never checked. Now its parameters must conform with those of the enclosing entry
  body or accept statement, and it cannot be an entry of a constant (9.5.4). Requeue through an access discriminant did
  not work (`requeue D.E`); it does now.
* The call in a timed, conditional or asynchronous select must be a call of an entry, of an entry renamed as a procedure,
  or of a primitive procedure of a limited interface (9.7.2 (3.2), 9.7.4).
* Two errors that step 2 had introduced are fixed: a default expression for a controlling access parameter was
  rejected (B610001), and G (O2) was accepted where O2 designates T'Class and T is still incomplete (B3A1011).
* An error in an instance, such as B831004 lines 364 to 367, is reported at the place in the generic unit.
* Tests: `testsuite/Ada2Y/overriding_errors`. The messages are on the same lines as with GNAT 16.2, except that GNAT accepts
  a class-wide procedure in a conditional entry call (issue 9 in the file of GNAT issues) and gives none for `Mutex` in
  `missing.adb`.
* Passing now: B940008 to B940011, B950002, B952005, B954001, B954005, and all tests of `Tests_RM_3_9_4`. Of the
  440 B tests that passed in the last full run, all still do.
* Found, but old and not fixed: `Y : access T'Class := X;`, where `X` is of the type `access T`, overflows the stack of the
  compiler (`Visit_Resolved` in `Dynamic`). It happens in `stt/work` too.
* B393005 line 138 and B393008 line 101 are not detected: a function with a controlling result that is inherited by an
  abstract null extension becomes abstract, so a nonabstract type derived from that one must override it.

### Step 9 (2026-12-29)

* Global and Nonblocking: a call that is changed to one of a hidden operation (`P@Access`, `P@Checked`, `P@Timed`,
  `P@Requeue`) is checked with the aspects of P (`Represented` in `Globals`, by name and source position). Before,
  a timed call through an interface was not checked for Global, and since step 2, no call with a controlling access
  parameter was checked for either aspect.
* Added, since it is the counterpart of a rule for overriding: an entry cannot implement a nonblocking procedure, and a
  protected subprogram that implements one must be nonblocking, 9.5 (54); the same for Global'Class
  (`Globals.Implementation_Error`). B950007 passes now.
* `X'Image` for a class-wide X whose type is a task or protected type raised Program_Error, since `@Class_Image` had no
  body for these types.
* `X'Tag` was rejected if the type of X is T'Class and T is an interface with a progenitor, or an abstract
  extension; also `T'Tag`. This is older, and not only about synchronized interfaces.
* `Pre'Class` of an interface is checked for dispatching calls, but not for a direct call `X.P` of an entry or
  protected procedure. GNAT does the same: `P` of the task or protected type is not the primitive subprogram that the
  aspect applies to.
* No change was needed for formal interfaces and formal derived types with such actuals, `Unchecked_Deallocation`, containers of
  references, and `-share all`: Ada2Y passes with `A2XI_SHARE=all`.
* Tests: `contracts`, `features`, `images` and `tags` in `testsuite/Ada2Y/synchronized_interfaces`; `access_parameters`,
  `global_calls`, `implementing` and `nonblocking_calls` in `synchronized_interface_errors`.
* Not done, and not about interfaces: the body of an entry is not checked for Global (that of a protected procedure
  is), so neither is a requeue statement in it. `for all R of V` over a container was left for
  `rm_4_5_8_quantified_expressions_plan.md`.

### Checks at the end (2026-12-29)

* Full ACATS, compared with the last full run (before item (C)): 475 B-tests pass (440 before), and 1707 of the 2671 others,
  91 of them for the first time. No test is lost, except for those that sometimes fail with the older builds too.
* The six language suites: only the known failures, after a correction. Since step 7, an instance with the actual type
  `Shape'Class` was rejected if Shape is abstract: in the instance the formal type is a name for the class-wide type
  (`Strict_Ada.Is_Class_Wide_Subtype`). Only `Ada202x/user_programs` had such an instance; now
  `Ada2Y/tagged/class_wide_actuals.adb` has as well.
* Compiled code (sources of step 9, d2a7298, before the two corrections): 245 programs print the same as with the
  interpreter, 91 are skipped, and the 4 that differ are those that differed before. All type descriptors agree.
* A renaming of an abstract function was rejected too, since the copy of an operation in the region of its type does not
  tell that it is a renaming (B831001).

### Step 6 (2026-12-29)

* Every task interface gets a hidden abstract function `Task@Number`, also if an ancestor has one, since the parser
  does not know the ancestors. A task type with progenitors declares it as well (`Task_Number_Function`).
* The parser still makes `X.Id@` of `X'Callable`, `X'Terminated` and `abort X`. The selection becomes a call of
  `Task@Number` if the type of X has no component `Id@` of its own (`Task_Number_Call`). `X'Identity` uses the same
  function.
* A prefix that is not a task gives one error, "expected a task ...".
* GNAT 15, 16.1 and 16.2 reject an implicit dereference in `R'Callable` for a value R that designates a task
  interface class; RM 9.9 (1) allows it.

### Step 5 (2026-12-29)

* `With_Timed_Calls` adds `p@Requeue (Self@; With_Abort@)` after a primitive procedure P with
  `Synchronization => By_Entry`. The name is in lower case, and there is only one for P and its companion `P@Access`. Its
  body raises Program_Error, and the wrapper of an entry overrides it. `Resolve_Requeue` changes the
  call `X.Requeue@p (...)` that the parser makes.
* A requeue with another target gives the error "must be an entry, or a procedure of a synchronized interface with ...".
  This is the part of step 8 about targets of requeue, except for the parameters (9.5.4 (5)).
* The aspect is kept for the semantic phase (`Semantic_Aspects`), for the checks in step 8.
* `T'Access` in the body of the task type T was rejected. The parameter of a task body is now a variable. The run time
  passes the address of its own copy of the task object, which outlives the task. This is not about interfaces, but
  C954027 needs it.
* GNAT rejects `Synchronization` for `procedure P (X : access T)`. RM 9.5 has no such rule.
* C954028 timed out once after it had printed PASSED, and not in 60 more runs. The other tests with requeue
  statements (C954010, C954013 to C954017) do that now and then as well.

### Step 4 (2026-12-29)

* `With_Timed_Calls` in `ada_strict.y` adds `P@Timed (S; ...; Wait@ : Duration)` after each primitive procedure P of a
  limited interface. Its body is `P (Interface'Class (S), ...)`. An entry that implements P gives a wrapper for
  `P@Timed` as well, which calls `T@Op@P@Select`. All other types inherit the body, and so P is called normally.
  This is the name used instead of `Select@P` in 3.2.
* `Resolve_Timed_Call` in `psc-trees-semantics-strict_ada.adb` looks at the call in the select statement. It is a direct
  entry call, or P has a `P@Timed`, or it is an entry renamed as a procedure. Only in the last case is the mode set
  before the parameters are evaluated.
* The parser knows interfaces only by their simple names. `Adapt_Companion` hides `P@Timed` if the type is another one
  with the same name.
* A hidden name must be in `Is_Primitive_Name` in `static.adb`. Otherwise calls of it do not dispatch, without any error.
* `F.P (A)` was rejected if F is a function without parameters that returns an access value. This is corrected; it is
  not about interfaces.
* For step 8: `select X.P; ...` is accepted if the type of X is not an interface and P is not an entry of X. It is
  illegal by RM 9.7.2 (3/2).
* For step 9: `Callee_Name` in `globals.adb` does not know `@Timed`.
* Found by the compiled-code check, not about interfaces: `Num_Locals` of a routine did not include the registers of
  its nested blocks, so that the compiler used the same numbers for inlined calls. A long routine did not compile
  (`variant_checks/uses.adb`).
* For step 8 as well, from the B-tests: `X.P` is accepted for a constant X if the first parameter of P is an
  access-to-variable parameter (B413003), and a call with an actual of type `access T'Class` is accepted where T is still
  incomplete, 3.10.1 (10.1/5) (B3A1011). Both errors were reported before only because legal calls were rejected too.
* Found, not corrected, and older than this work: a task that is itself the result of a function is not activated if no
  object is declared for it, so `F.E` waits forever (C413006). It works for a component of a function result.

### Step 3 (2026-12-29)

What differs from the design below:

* Every call with an actual that designates a type with a companion is rewritten, also if it does not dispatch. A
  companion called for an object of a specific type has the same effect as P.
* The companion of a null procedure is null too, with checks of the other parameters, so that it can be inherited from
  any progenitor. The parser makes up to three wrappers named `Op@Access` for each protected operation or entry.
* `Inherited_Null_Procedures` is now `Inherited_Interface_Operations`. It also gives an abstract type copies of the
  abstract operations that it inherits from progenitors other than the first, which could not be called
  through the class of a derived interface. It compares the types of parameters, not just how many there are.
* These copies are inserted right after the declaration of the type. Before, they were at the end of the
  package. A type derived in the same package had taken its operations from the parent before that, so the
  descriptors of the two did not agree, and a dispatching call could reach the wrong operation. This was possible for null
  procedures before this work.
* Overloaded protected operations could not be called from outside of the package, except for one of them. Corrected.
* Not done: functions with a controlling access result; operators with controlling access parameters.
* For step 7: an object, component, allocator or function result of an abstract type is not rejected (3.9.3 (8)). B393009
  and B393013 each lost one error with step 2. It was reported only since interfaces were concurrent types
  of ParaSail, which must be initialized.
* Found, not corrected: a call `P (X)` of a primitive operation is accepted without a use clause for its package.

### Step 3, design (2026-12-29)

* A subprogram `P (X : access T; ...)` declared in a package gets a companion, `P@Access`, with the object itself
  as its parameter (`in out T`; `in T` for `access constant T`). Its body is `P (X'Unchecked_Access, ...)`. It is
  abstract or null if P is.
* The parser makes companions, since `access T` is visible in the syntax. As in step 2, a hook in the first pass
  gives a companion a hidden name if T is not a tagged type declared in that package.
* The companion enters the module of the type, although its name has an "@", so it is inherited, overridden
  and dispatched like any other primitive. The suffix must be recognized next to `Is_Used_By_Streams`.
* A call of P is rewritten to `P@Access (A.all, ...)` if there is a companion with that number of parameters,
  and the actual A designates T'Class or a type for which there is no P with its own access parameter. For an actual
  `Obj'Access`, the operand is `Obj`. Calls with a specific type and a P of its own stay as they are.
* `Obj.P (...)` and `Ptr.P (...)` are rewritten in the same way if there is no other P for a prefixed call.
* A null access value must raise Constraint_Error in such a call (3.10.2; RM 3.9.2 has the parameter exclude null).
* Wrappers of step 2 with an access parameter need companions too.
* Messages must not show the suffix (`Without_Select` does this for step 1).
* A program with P and its companion both written by hand gives the same output as with GNAT, for interfaces,
  derived types and inherited subprograms. Functions with an access result (3.9.2 (4)) are not included.

### Step 2 (2026-12-29)

* `Declare_Implementation` in `ada_strict.y` makes three subprograms for each operation of a unit with progenitors.
  When they are declared (first pass), `Adapt_Implementation` in `psc-trees-semantics-strict_ada.adb` looks for
  inherited subprograms that conform. The Nth subprogram gets the profile of the Nth one that has a different
  first parameter (`in`, `in out`, access). The rest get a hidden name.
* The names of the parameters are those of the inherited subprogram (RM 9.4 (11.1/3)), but defaults are still
  those of the entry.
* Private operations implement subprograms as well. The RM has no exception for them.
* The subprograms for access parameters are there, but they dispatch only after step 3.
* `X.P (A)` calls the entry directly, so Pre'Class of an inherited P is not checked for it. For step 9.
* Until step 8, a wrong B-test can report "Compiled code not available" for bodies that are missing.
* GNAT 15 crashes if a protected type inherits a null procedure from a progenitor, and
  `X in T'Class` or `X in T` can be False for a protected type T with progenitors.
* A discriminant `G : access P`, used as `G.Op` in the body of a task or protected type, was rejected. This is
  corrected; it is not about interfaces.

### Step 1 (2026-12-29)

* The hidden procedure of an entry E is `T@Op@E@Select (Self@, Family@, A ..., Wait@)`. Its name contains
  `@Op@`, so the checks of Nonblocking and Global treat it as the entry. A conditional call is the same
  as a timed call with `Wait@ => 0.0`, so there is no special value. `Wait@` comes last, since the delay
  expression is evaluated after the parameters (RM 9.7.2 (4/2)).
* `Selected_Call` in `ada_strict.y` makes the call. If the prefix is not a task or protected object, the
  semantic phase restores it (`Resolve_Timed_Call` since step 4). This is for `P.Proc (X)`, where `Proc` is an entry renamed as a
  procedure. These calls, and `Proc (X)`, still set the mode before the parameters are evaluated.
  Step 4 can use the same place for calls through a limited interface.
* Error messages show the call as the user wrote it (`Without_Select` in `psc-messages.adb`).
* GNAT 15 rejects a timed or conditional call of an entry that has a precondition, and evaluates the
  defaults of an entry family wrongly if it has one. We accept both.
