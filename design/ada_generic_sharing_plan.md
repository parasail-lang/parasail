# Plan: shared generic instances for strict Ada

**Question.** Strict Ada (`.ads`, `.adb`) expands every generic instance like a
macro. What would it take to do that only for instances inside a subprogram or
task body, and to use ParaSail's full sharing for all other instances?

**Short answer.** It is feasible, and more of it works today than expected. The
existing mechanism already runs operations, formal objects, formal
subprograms, exported types, nested generics and variables of a package. The
work is in five places: the identity of an instance, names of the instance,
formal types that are weaker or stronger than ParaSail interfaces, constraints
of actual subtypes, and a rule for falling back to macro expansion. The last
one makes the change safe to do in steps, since a generic that sharing cannot
handle yet keeps working as it does now.

**Status (2026-12-26):** step 1 is done: each generic is analyzed once for its
errors. Step 2 is done in a different way than planned, and is off by default:
with `-share library` or `-share all`, the bodies of instances call one shared
copy of the body where that is possible. See "Step 1 as built" and "Step 2 as
built", which also has the measurements.

## How it works now

* **Strict Ada.** `Instances.New_Template` takes the tree of a generic unit
  away in the first pass. Before step 1 the generic itself was never analyzed.
  `Expand_Instance` (`psc-trees-semantics-static.adb`) copies the tree for each
  instance, with declarations of the actuals in front.
* **ParaSail and the dialects.** A module with parameters is analyzed and
  compiled once. An instance is a type descriptor that holds the actuals
  (`Parameters`), nested types, nested objects and operations. The code reaches
  all of these through its static link. If an actual is not an instance of the
  formal's interface, an operation map (`design/op_map.txt`) translates the
  numbers of the operations.

## What was measured

Small generic packages in the dialect (`.a2x`), which uses full sharing:

| Feature of the generic | Result |
|------------------------|--------|
| operation of a formal type, `X'Image`, `X = X` | works |
| formal object, formal subprogram | works |
| exported record type, two types where one contains the other | works if named as `G (Integer).Box`, or if the type is inferred |
| the same type named through the instance, `P.Box` | **"Box is not defined in P"** |
| exported private type | the same: only `P.Box` fails |
| exported constant used outside, `P.Limit` | **internal error**, "Object not yet assigned a location" |
| generic instantiated in another generic with its formal type | works |
| variable in the package body | works, but **two instances with equal actuals share it** |
| instance at library level, named in a `with` clause | **"Module not found"** |
| error in the body of a generic that is never instantiated | reported |
| operation that the formal type does not have | reported |

The shared variable in detail: with `P` and `Q` both `new G (Integer)`, two
calls of `P.Bump` and one of `Q.Bump` give 3 for both counters. Ada requires 2
and 1. Descriptors are found by name, and the names are equal
(`Install_Type_Desc_By_Name`).

**Cost of macro expansion:** a program with 1, 5 and 20 instances of
`Ada.Containers.Vectors` takes 0.44, 0.77 and 2.0 seconds, so each instance
costs about 0.08 seconds. A program without any takes 0.35.

**Instances in ACATS 4.2** (approximate, without the B tests): 177 instances
in 93 files are outside subprograms and tasks, and 2101 in 777 files are inside.
So the suite says little about sharing unless sharing can be forced; see
"Tests" below.

## Reasons to do it

* **Errors in the generic itself are found** once, against its formal
  parameters, even if it is never instantiated. Most BC tests need this. It is
  the largest gap in legality checks, and phase 1 alone provides it.
* Less time and memory for programs with many instances, and one copy of the
  code in listings and compiled output.
* The rules of Ada come out naturally: in a shared body, an operator on a formal
  type can only be an operation of the formal. With macro expansion a formal
  `"<"` also captures `"<"` on other operands of the same actual type, a known
  bug (see `ada_rts_notes.md`).
* A generic can be compiled before its instances are known.

And reasons against:

* **Two mechanisms** for one feature, which must agree. Differences show up
  as programs that behave differently after an instance is moved.
* Shared code is slower at run time: operations of a formal type are indirect
  calls, while an instance of `Vectors` with `Integer` now uses the
  instructions for integers directly. This has not been measured.

## Which instances are shared

An instance is shared if **all** of these hold, and otherwise is expanded:

1. It is not inside a subprogram body, task body, entry body or block. An
   instance in a package inside such a body counts as inside.
2. The generic itself is declared outside such bodies. This follows from 1.
3. The generic is *sharable*: it uses nothing in the list under "Fallback".
4. An instance inside a generic that is shared is itself shared, with the
   enclosing formals as actuals. If its generic is not sharable, neither is the
   enclosing one. An instance inside an expanded copy follows rule 1 at the
   place of the copy.

Rule 1 has a good reason besides simplicity. State of a shared instance lives in
a type descriptor, which exists once, for as long as the program runs. A package
in a subprogram needs its own variables in every call.

## What has to be done

### 1. Identity of an instance

Each instance needs its own descriptor even if the actuals are equal, for its
variables, and since `P.Box` and `Q.Box` are different types in Ada. The
simplest way is a hidden last formal parameter, an integer that is different
for each instantiation. It becomes part of the name of the descriptor and of
the types in it, and nothing else needs to know about it.

For a nested instance the hidden actual has to combine the number of the
instantiation with that of the enclosing instance, or two instances of the
outer generic would share the state of the inner one. If the enclosing
instance is already part of the name, that is enough; this has to be checked.

### 2. Names of the instance

* `P.Box`, `P.Limit` and `use P` must find what the generic declares, with the
  actuals substituted (`Substitute_Actuals`). Strict Ada finds names of a
  package in its region. A shared instance would get a region whose symbols
  refer to those of the generic, as `Rename_Package` does, and each reference
  would carry the instance as its type region.
* An instance as a library unit must be found by its name in a `with` clause.
* Overloading between instances with `use P; use Q;` depends on the substituted
  profiles. `Num_Visible` (the end of the visible part) comes from the generic.
* The message for an error must name the source type, not `P<>` or a hidden
  parameter.

### 3. State, elaboration and constants

* Nested objects are evaluated when the descriptor is finished, possibly on
  demand. Ada elaborates an instance at its place in the program, with its
  statements. The expanded form already moves statements into a function that
  a constant calls (`Move_Statements`); a shared instance needs the same, called
  at the point of the instance. Until then a descriptor must not evaluate
  nested objects.
* Fix `P.Limit` outside the generic. `design/nested_constants.txt` describes
  `Store_Type_Related_Const_Op`, which is meant for this.
* Controlled objects and tasks in a shared package must be registered with
  the environment task in the order of elaboration.

### 4. Formal types

A ParaSail formal names an interface, and the actual needs its operations. Each
class of Ada formal types needs an interface in the library, or one that is
built from the declaration, plus attributes:

| Formal | Operations and values that the shared body needs |
|--------|--------------------------------------------------|
| `private` | assignment, predefined `"="`, `'Size`, finalization, default initialization |
| `limited private` | default initialization and finalization |
| `(<>) private` | as above; objects only with an initial value |
| `(<>)` | `Countable`, `'First`, `'Last`, `'Pos`, `'Val`, `'Image`, `'Value`, `'Width` |
| `range <>`, `mod <>` | the same, and arithmetic, literals through a conversion from `Univ_Integer`, `'Modulus` |
| `digits <>`, `delta <>` | arithmetic, conversions, `'Digits`, `'Small` and the other attributes |
| array | `Indexables` with the index and component types, bounds, aggregates |
| access | `null`, `.all`, allocator |
| derived, tagged | operations of the ancestor, dispatching, extension |

Two traps:

* **Predefined operators reemerge.** `"="` of a formal private type that is not
  tagged is the *predefined* one, even if the actual has a `"="` of its own (RM
  12.5). An operation map finds operations by name, so it would take the wrong
  one. The same holds for `"<"` of a formal discrete type. Hidden names for the
  predefined operators would avoid it. Now the choice is made during analysis
  (`Needs_Predefined_Equality`), where the actual type is known.
* **Literals.** `X + 1` with `range <>` needs a conversion from
  `Univ_Integer` at run time, and it must raise `Constraint_Error` in the
  right cases.

### 5. Constraints of the actuals

The actual can be `Natural`. Macro expansion declares `subtype T is !Natural`,
and the usual checks follow. In a shared body the checks have to use values of
the instance:

* Bounds are already constants of a hidden name in the region of a type (see
  `design/subtype_bounds.md`). For a scalar formal, hidden formal objects
  for the first and last value would be added.
* A formal private type needs a check too, for example when a function returns a
  value of type `T` that the body computed with a formal function. This check is
  an operation that does nothing for a type without a constraint.
* A discriminant constraint or the bounds of a constrained array are needed to
  create objects of the formal type. This is the hardest case, and a candidate
  for the fallback.

### 6. Formal subprograms and packages

* Formal subprograms work already. To do: defaults (`is <>`, `is Name`),
  attributes and operators as actuals (`Operator_Renaming` makes a function
  for these), subprograms declared in the same package as the instance,
  and parameter modes that differ in how a value is passed.
* A **formal package** is another type parameter whose own actuals must be
  visible in the body. ParaSail expresses this as `Indexables <Elem, Index>`
  with actuals of formals (`Actuals_Of_Formals`), so there is a model for it.
* **A generic subprogram** is already represented as a package that contains
  the subprogram.

### 7. Fallback

`Instances` keeps the tree as now, so both forms are always available. A
generic is not sharable, at first, if it

* extends a formal tagged type (`type D is new T with …`). The place of the new
  components depends on the size of `T`;
* derives from a formal type;
* has a formal type with discriminants, or a formal private type that is used
  without an initial value and whose actual has a constraint that is not scalar;
* declares tasks or protected types;
* uses `'Access` or `Unchecked_Conversion` on something of a formal type;
* has a formal package (until step 5 of the plan).

The first item is a property of the generic; the third depends on the instance
also. Both are known before any code is made. An option that reports which
instances are not shared, and why, would help.

## Step 1 as built

The generic unit is analyzed as a hidden instance named `G@Sample`, whose actual
parameters are declarations made up from the formals ("stand-ins"). It is an
ordinary expanded instance otherwise, so all the rules for names, bodies that
come later, child units and nested generics are shared with real instances.

* **Stand-ins for types** come from the parser. `Formal_Type` in
  `ada_strict.y` puts the declarations into a module in the `Type_Definition` of
  the formal, which ordinary instances ignore:

  | Formal | Stand-in |
  |--------|----------|
  | `private`, `limited private`, `tagged private` | a record without components, with the same discriminants |
  | `(<>)` | an enumeration type with two hidden literals |
  | `range <>`, `mod <>` | an integer type with 32 bits, a modular type |
  | `digits <>`, `delta <>`, `delta <> digits <>` | a type with 6 digits; fixed point types |
  | array, access, interface | the type as given |
  | `new A`, `new A with private` | a derived type; an extension without components |

* **Other formals** (`Sample_Of` in `psc-trees-semantics-instances.adb`): an
  object is a constant or a variable with the value
  `A2X.Core.Sample_Values <T>."any"`, which is never called; a subprogram is
  a declaration without a body; a formal package is a sample itself, with the
  actuals that are given and stand-ins for `<>`.
* **When.** `New_Template` queues the sample, and `Static.Check_Generic_Units`
  analyzes all of them after code generation, or after the second pass if that
  found errors. So the samples can't affect the code of the program. A generic
  inside a sample is queued in turn; one inside a real instance is not, since
  the sample of the outer generic covers it.
* **The library is not checked**, to save time. With `A2XI_CHECK_LIBRARY=1` in
  the environment it is. All 41 units with generics in `lib/ada_rts` pass.
* An error in both the generic and an instance is reported once, since messages
  are reported once for each line. `@Sample` is removed from messages.

Two checks had to move from code generation to the second pass, since a sample
has no code: assignment to a constant, and an ordering operator for a type
that has none (`<` for records was accepted before, also outside generics).

**Found on the way:** the declarations of an instance were put in an order in
which types come first (`Put_Types_First`), but not those of an ordinary
package. An instance of `Ada.Containers.Vectors` as a library unit did not
compile for this reason, and neither did a library package with a deferred
constant as the default of a parameter. Both work now.

**What is still not found:**

* An actual that does not match its formal, such as `Float` for `(<>)`. This
  is the subject of most remaining BC tests (BC32, BC34, BC35, BC50 to BC54).
* Rules about formal types that a stand-in satisfies by being more than the
  formal promises: objects of a type with `(<>)` discriminants, assignment of a
  limited private type, static expressions with `'First` of a formal type.

## Step 2 as built

**The idea: share the body, not the package.** An instance keeps its own
expanded *declaration*. Only its *body* is different: each subprogram calls the
one with the same name in a shared unit.

    package IS1 is new Sums (Integer, "+", 0);      --  becomes

    package IS1 is
       subtype T is Integer;  Zero : constant T := 0;  function "+" ...
       function Three (X, Y, Z : T) return T;
    end IS1;
    package body IS1 is
       function @Actual_2 (A, B : T) return T is (A + B);
       function @Actual_3 return T is (Zero);
       function Three (X, Y, Z : T) return T is
         (Sums@Shared <T, @Actual_2, @Actual_3>.Three (X, Y, Z));
    end IS1;

`Sums@Shared` is a parameterized module as in ParaSail, analyzed and compiled
once. This avoids most of the plan's hard parts:

| Part of the plan | Why it is not needed |
|------------------|----------------------|
| hidden identity | types, constants and the instance itself are declared in the expanded declaration |
| names of the instance, `use`, library units | the same |
| constraints of the actuals | the forwarding subprogram has the profile of the instance, so it checks parameters and results |
| elaboration of constants and formal objects | done in the declaration, in its place |

It also gives the fallback for free, since the choice is made when the body of
an instance is needed, and any instance can be expanded instead.

**Where it is.** `Share_Unit`, `Is_Shared_Instance` and
`Second_Pass_Of_Shared_Units` in `psc-trees-semantics-static.adb`;
`Why_Not_Shared`, `Make_Shared` and `Forward_Body` in
`psc-trees-semantics-instances.adb`.

**What is shared.** Generic subprograms and packages whose declaration and body
contain only subprograms, with formal private types, `in` objects and
subprograms. The actual types are scalar types, and untagged records without
discriminants, if the body has no variable without an initial value. An instance
inside a subprogram is only shared if all formals are types (see below).
`-share report` gives the reason for each instance that is not shared.

**Findings**

* **The parameters of a shared unit are determined once,** when the program
  starts. They can't be local to a subprogram, which can be called many times or
  recursively. The first version did not see this, and passed all tests; a loop
  with a few thousand calls then ended in a memory error. This is the real
  reason for the rule in the question at the top of this note: share only
  outside of subprograms and tasks.
* For the same reason a formal *object* is passed as a function that returns its
  value. Its value may be known only when the instance is elaborated.
* `=` of a formal private type needs the operation `"=?"` of the actual. The one
  of a record had no number as an operation of its type, since the type was not
  finished when it was analyzed. Untagged records have it now. Access types
  need the same before they can be shared.
* A shared unit can be created during the second pass, by an instance in a
  subprogram. Then its declaration is analyzed at once, and its body at the end.

**Bugs found on the way that also affected expanded instances:**

* An operator as an actual, `new G (Character, "+")`, always meant the
  predefined one, unless it was a relational operator.
* A library-level instance with a predefined operator as actual caused an
  internal error.
* If an instance gives two subprograms the same types, the body of one was taken
  for the other (A83009B). The names of the parameters decide now.

**Tests.** `testsuite/Ada2Y/generic_sharing` runs each program in all modes and
compares with GNAT. All 33 test directories of strict Ada give the same output
with `A2XI_SHARE=all`, and ACATS 4.2 has the same 1584 passes as without
sharing. That says less than it seems: most generics in the ACATS are declared
inside a subprogram, and those are always expanded. Only 8 of the 2600 tests
have a shared instance.

**Measurements**

| | Expanded | Shared |
|---|---|---|
| 120,000 calls of small operations on `Integer` | 0.62 s | 0.94 s |
| the same on a record with two components | 1.08 s | 1.41 s |
| program with 1 instance of a package with 40 subprograms, in all | 0.40 s | 0.41 s |
| the same with 20 instances | 0.98 s | 0.61 s |

So a call costs 30 to 50 percent more if the operation is small, and an
instance of a large package costs 0.01 instead of 0.03 seconds.

**Why instances are not shared.** Reasons given for the instances in the ACATS,
library units included, with `-share report`:

| Instances | Reason |
|-----------|--------|
| 1288 | generic unit declared in a subprogram |
| 783 | a child unit, such as `Ada.Unchecked_Deallocation`; most have no body worth sharing |
| 554 | a formal type that is not just private, mostly scalar (`Integer_IO`) |
| 60 | no body |
| 77 | types, constants, variables or packages in the declaration or body, formal packages |
| 31 | type or package declared in a subprogram as actual |
| 26 | formal `in out` object |
| 25 | *(shared)* |
| 7 | formal object or subprogram, instance in a subprogram |
| 5 | generic declared in an instance, array or excluded record as actual |

A generic unit declared in a subprogram can't be shared even with `all`: the
shared unit is analyzed before the declarations that it can refer to. An earlier
version tried it, and lost five ACATS tests.

**Assessment.** Sharing makes programs slower and saves little time in analysis,
so the default is `none`. The next steps would have to be done for scalar
formals first (step 4), the largest group. Those need all the attributes and
predefined operators as parameters of the shared unit, which makes calls slower
still. The containers, where expansion costs most (about 0.1 s for each instance),
need nearly everything: exported tagged types, state, and controlled types. The
recommendation is to stop here until there is a reason other than speed, such
as a code generator for which the size of the code matters.

## Order of the work

| Step | Contents | Gives |
|------|----------|-------|
| 1 | Analyze each generic once with its formals, only for errors, and still expand all instances | errors in generics, better BC results; no effect on correct programs |
| 2 | Hidden identity; names, types, constants and `use` of a shared instance; instances as library units | sharing for packages with formal objects, subprograms and `private` types |
| 3 | Elaboration in order, statements, state, controlled objects | packages with variables |
| 4 | Scalar formals with attributes and constraints | generic input and output packages (`Integer_IO`), numeric generics |
| 5 | Formal packages, arrays and access types, nested generics | most of the containers |
| 6 | Tagged formals without extension, limited types | the rest that is reasonable |

Step 1 is worth doing whether or not the rest follows. The formals can be
represented by the interfaces of section 4, or as a first approximation by an
expanded copy in which each formal type is a new private or derived type. That
copy is analyzed, and no code is made for it.

After step 2 there is a natural point to measure run time and to decide
whether the rest is worth it.

**Effort.** Step 1 and step 2 are each about the size of the generic part of
phase 4. Step 4 is the largest, since each attribute and each check of a
formal type has to be found and redirected. The risk is mostly in
`Substitute_Actuals`, which all five languages use.

## Tests

* An option, for example `-share all|library|none`, that overrides rule 1.
  With `all`, the 777 ACATS files with instances in subprograms also test
  sharing. All of the probes above were instances inside a procedure, so this
  works as far as variables of the package are not reused by a second call.
* Every program in `testsuite/Ada2Y/generics` and `containers` run in each mode,
  with the same output.
* The BC tests for step 1.
* All five language suites, since the shared semantics change.

## Alternatives

* **Share only the analysis.** Step 1 alone, with macro expansion for code. It
  gives most of the benefit for users (errors) at a fraction of the risk.
* **Cache expansions.** Two instances of the same generic with the same
  actuals, and no state, could use one copy. This saves time only for programs
  that repeat an instance, which seems rare outside the library.

**Recommendation:** do step 1 first, then step 2 with the fallback, and measure
before going on.

## Decisions

1. **Types of instances (user, 2026-12-26).** In the dialect, as in ParaSail,
   instances with the same actuals give the same type. It may follow either
   rule, whichever is simplest to implement. In strict Ada, `P.Box` and `Q.Box`
   are different types.
2. **Structural instantiation** is planned: the GNAT extension with anonymous
   instances, where those with the same actuals are a single instance. It is
   partly implemented in the dialect. Once strict Ada has it, `P.Box` and
   `Q.Box` can be the same type if `P` and `Q` both rename anonymous instances.
   So the hidden parameter for the identity must be left out for these.
3. **Forwarding bodies** (step 2, 2026-12-26) instead of sharing the package as
   a whole. Since types are declared in the expanded declaration, instances
   declare different types, as strict Ada requires.
4. **Order (user, 2026-12-26).** Step 1, then the later steps, with this note
   updated and everything committed after each.

## Open question

Whether to go on with steps 3 to 6, given the measurements in "Step 2 as
built". Sharing makes a library-level instance slower, not faster.
