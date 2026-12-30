# Plan: `lib/aaa.a2i` in (nearly) standard Ada syntax

Plan of 2026-12-29, requested by the user. Nothing is implemented. The probes in section 3 were
made with a private copy of the sources at 287f562; no source in the repository was changed.

**Question.** What would it take to write `lib/aaa.a2i` in more standard Ada, so that the strict
parser (`ada_parser/`) can read it, while it stays the basis for the declarations of arrays,
numeric types and access types? Would AI22-0sgi-1 (structural generic instances) and perhaps
AI22-0idt-1 (inference of dependent formal types) have to be supported?

**Short answer.**

1. It is feasible, and can be done one package at a time, with the dialect and the strict parser
   both in use meanwhile.
2. The syntax is the smaller part. What matters is that the generics of `aaa.a2i` must stay *shared
   parameterized modules*. Strict Ada expands its own generics like macros, which would be wrong here.
   Opening that gate for the core library took a few lines in a prototype, and a generic
   written in strict syntax then worked.
3. The *notation* of AI22-0sgi-1, `G (X).T`, is needed, and mostly works already for units of the core.
   Its *rules* do not fit the core library, which has to be exempt from some of them (section 5).
   Supporting the AI for users' generics is a separate and larger project.
4. AI22-0idt-1 is **not** needed for `aaa.a2i`. It is small, independent and useful to users.
5. Some notation stays that is not Ada: quoted names such as `"from_univ"`, `T'First` as the name of a
   function, and a few others. It will be allowed only in the library (section 10).

## 1. What `aaa.a2i` uses that is not Ada

5781 lines, of which 4192 are code; 62 packages (28 of them generic) and 20 test procedures. The counts were
made with regular expressions, so they are approximate.

| Construct | Number | In strict syntax | Needs front-end work? |
|---|---|---|---|
| layout instead of `;` and `begin`; declarations among statements | > 1000 lines | write them | no |
| `A [I]` for indexing | 136 | `A (I)` | no |
| `\|X\|` ("magnitude") | 56 | `X'Length`, `abs X`, or a function | no |
| `External_Name => #name` | 281 | `"#name"` | no, the strict RTS does this already |
| `#less`, `#True` and so on | 92 | see 4.6 | yes, or a function per literal |
| formal objects, variables and components named `Range`, `Digits`, `Delta`, `Mod` | 6 | rename | no, but positional or renamed actuals must follow |
| specs that are followed by unrelated specs and bodies in one file | all | one unit after another, or a file for each | order only |
| `G (X).T`, a structural instance | 115, of which 63 `Countable_Ranges` | the same | yes, 4.1 and 4.2 |
| generic without actuals, using all defaults: `Integers.Integer`, `Floats.Float` | 5 | the same, or give the default | yes, 4.2 |
| `type T is new Countable` as a formal type | 27 | the same | yes, 4.3 |
| quoted names that are not operators: `"=?"`, `"from_univ"`, `"indexing"`, `"[..]"`, `".."`, `"check_range"` … | about 70 names | the same, in the library only | yes, 4.4 |
| `function T'First …`, a function that defines an attribute | 236 (specs and bodies) | the same, in the library only | yes, 4.4 |
| `return aliased [constant] T` | 25 | see 4.5 | yes |
| `null` as a value of any type, `X is null` | 86 | see 4.5 | yes |
| private type completed by a record in the *body* | most types | in the private part | yes, 4.5 |

## 2. How the generics differ

| | Dialect, and `aaa.a2i` | Strict Ada |
|---|---|---|
| Representation | one parameterized module, analyzed and compiled once | a template; each instance is a copy (`psc-trees-semantics-instances.adb`) |
| Identity | by the actuals: `G <X>` is the same everywhere | each instantiation is distinct |
| Cost of an instance | a type descriptor | about 0.08 s for `Vectors` ([ada_generic_sharing_plan.md](ada_generic_sharing_plan.md)) |
| Match of actual and formal | by structure: the actual has the operations of the interface | by class of type |

Every array, enumeration, numeric or access type in a user's program is an instance of a core
generic, made by the parser (`Module_Instance` in `ada_strict.y`). With macro expansion, each of them would copy
a package such as `Array_Types` (about 400 lines), and two mentions of
`Countable_Ranges (Integer).Countable_Range` would be different types. So the core has to keep the first
column. This is already a "structural instance", which is why the notation of AI22-0sgi-1 fits so well.

## 3. What was tried

First with the installed `a2xi`, on small files in strict syntax:

| Probe | Result |
|---|---|
| strict program names a core generic of the dialect: `A2X.Core.Countable_Ranges (Integer).Countable_Range` | **works today** |
| the same for a strict generic: `Ada.Containers.Vectors (Positive, Integer).Vector` | "Too many parameters in module instantiation" |
| `Import`, with `External_Name => "#…"` | allowed in `lib/ada_rts` only, which is what we want |
| `function "from_univ" …` | "not an operator that can be declared", even in the library |
| `function T'Twice …` | syntax error |
| `new Ada.Unchecked_Deallocation (Name => P)` (AI22-0idt-1) | "Missing actual for generic formal Object" |
| dialect: `begin`, `A (I)` for indexing, semicolons everywhere | **works today** |
| dialect: private type completed in the private part | "Hiding of … not permitted" |

Then with a prototype that has three changes, each limited to library files: `Check_Designator` accepts any quoted name;
`New_Template` is not called for a generic of the core; and a formal `type T is new X` keeps `X`
rather than a stand-in for the analysis of a sample.

| Probe, in strict syntax, below `A2X.Core` | Result |
|---|---|
| `generic type Bound_Type is new A2X.Core.Countable; package My_Ranges`, with a record, and a function that uses `R.Last - R.First + 1` | **works**; two uses of `My_Ranges (Integer).My_Range` are the same type |
| the formal type given as `A2X.Core.Countable.Countable` | internal error, "Assoc_Type_Region has no definition" |
| type with an imported `"from_univ"`, `"to_univ"` and `"+"`; `X := X + 4` in a program | **works** if the full type is visible, as a record or a derived type |
| the same with a private type, completed in the private part | literals are not converted: the operation is not found for the full type |
| package that names an instance with its own type, `Countable_Ranges (Int_Test)`, through a subtype | **works** |
| an instance as the result type itself, `return G (X).T` | syntax error; it works in object and subtype declarations |
| component whose type is an instance on a formal type, or `Univ_Integer`, without an initial value | "there is no attribute Default" |
| generic with a record type and a formal object that has a default | the default value of the record (`T@Init`) has the wrong type |
| `return aliased constant T`; `X is null` | syntax errors |
| explicit `package P is new My_Ranges (Integer)` | "Generic unit not found", since there is no template any more |

Conclusions: the approach is sound, the gates are few, and the remaining failures are separate problems,
mostly in what the strict parser adds to a record type (`T@Init`, `'Default`). A complete core package such as
`Array_Types` was **not** tried.

## 4. Front-end work for the core library

### 4.1 A predicate for core units

"Is this a unit of the core?" is now answered in several ways: `Is_In_Library` twice (by the directory
`/ada_rts/`), `In_Library` in `psc-interpreter.adb` (by the name `aaa.a2i`), `Is_In_Standard_Library` in
`psc-symbols.adb` (by the prefix `A2X`). Make one predicate for *core* (`A2X.*` in the installed library, and
`package Standard`) and one for *library* (core or `ada_rts`). A user's own unit named `A2X.Foo` must not
become a core unit. Everything below is allowed for core units only, unless noted.

### 4.2 Generics stay modules

* `psc-trees-semantics-static.adb`, "This is a generic unit": do not make a template for a core unit.
* A body then has no template to go to; keep it as the body of the module. Move its statements, if any, as now.
* Accept an instance name wherever a subtype mark can be, also as a result type.
* Allow a generic name without actuals if all formals have defaults. (AI22-0sgi-1 requires at least one actual.)
* Explicit instantiation of a core generic: make `P` a renaming of the structural instance. Strict units
  do not need it at present, so an error message would also do.

### 4.3 Formal types that are interfaces

`type Bound_Type is new Countable` is a formal *derived* type by its syntax, but `Integer` is not derived
from `Countable`: it only has the operations. Standard Ada would say `type T is private;` with a list of
`with function … is <>`, which for `Countable` is about 15 operations at each generic, and the engine would have to pass
them. Keep the notation, with the meaning that it has in ParaSail, as a documented deviation of the core.
Both `Countable` and `Countable.Countable` should be accepted; the second is the proper Ada name.

### 4.4 Names of operations

* Allow any string literal as a designator. About 70 names are used, and more than 50 places in the front end look them up by these
  names, so renaming them would gain little and cost much. A quoted name also cannot be hidden by a user's operation.
* Allow `T'Attr` as a designator. The dialect represents it as a `Property`, so only the grammar and `Check_Designator` are
  concerned. *Alternative:* `"T'First"`, or an aspect that names a function. An aspect is closer to Ada, but 236
  operations would need two names each.
* Case: the strict parser folds names to the spelling first seen. `aaa.a2i` is parsed first, so this already works for its
  spellings, but names that differ only in case, such as `Red` and `red` in `Test_Array`, have to change.

### 4.5 Types and values

* **Private types.** Fix the search for `"from_univ"` and `"to_univ"` when the full type is in the private part
  (`Find_Op_For`: the module of the operand's type is the record, not the private type). *Workaround:* make the full type
  visible; users do not see the core anyway.
* **Default values.** Do not generate `T@Init` and `'Default` for record types of the core. Its objects have the ParaSail
  meaning: null until assigned.
* **Predefined `"=?"`.** The parser declares one for every record, which collides with an explicit one. Leave it out if the package
  declares its own.
* **Null.** Allow `null` as a value of any type in core units, and use `X = null`, or add `X'Is_Null` or an imported
  function. This is the ParaSail feature that is hardest to express in Ada; it is used in 86 places, many of them in containers that may leave (4.7).
* **Results by reference.** `return aliased T` has no counterpart in Ada; the closest is a type with
  `Implicit_Dereference`, which costs a record for each access to a component. Accept `aliased [constant]` before a
  result subtype in core units. *Alternative:* an aspect, `with Returns_View`, which keeps the syntax standard.

### 4.6 Universal enumeration literals

`#less` is a value of `Univ_Enumeration`, a type of the engine. `Ordering` and `Boolean` are known to the front end and the
interpreter, so they can't become ordinary enumeration types, which are made with `Enums`, itself part of the core.
Proposal: write `'#less'`-like values as a call, `Literal ("#less")`, with an imported function, or as constants declared once
(`Less : constant Univ_Enumeration`). Only `Ordering`, `Boolean` and the tests need them. The lexer then stays as it is.

### 4.7 What can leave first

Less to convert, and less to parse in each run:

| Part | Lines of code (approx.) | Used by |
|---|---|---|
| `A2X.Test.*` and `Test_Str` | 370 | nothing but themselves; move to `testsuite/Ada202x`. Exception: `Test_Operation_Descriptor` must stay linked in |
| `Closed_Intervals` | 27 | one of these tests |
| `Access_Types`, `Access_All_Types`, `Access_Const_Types`, `Aliased_Objs`, `Storage_Pool` | 105 | access types of the *dialect* parser |
| `Vectors`, `Containers.Arrays`, `Keys`, `Key_Value`, `Atomic`, `IO`, `Time`, `Clock`, `Random` | 660 | dialect tests and examples; no unit of `ada_rts` and nothing else in the core |

The last two rows can go only when the `.a2x` files are converted or dropped, or into a second file, `aaa_dialect.a2i`, that
only the dialect loads.

## 5. AI22-0sgi-1: the core is not a normal user of it

Compared with version /02 of the AI (2026-12-29):

| Rule of the AI | `aaa.a2i` |
|---|---|
| the actual for a formal object is a static expression | `Integers (Lo .. Hi)` has a range, `Enums ([#a, #b])` an array. Only the parser writes most of them |
| at least one actual | `Integers.Integer` |
| the generic unit is preelaborated | true in spirit; needs the aspect on each unit |
| no name of an instance within the declaration of a unit on which the instance depends | broken by design: `Univ_Integer`, `Integers` and even `Countable` declare a `".."` that returns `Countable_Ranges` of their own type |
| actuals match by the rules of 12.7, so `Positive` and `Integer` differ | the engine compares types; constraints are handled by the strict front end outside of the instance |
| actuals match formals by the rules of 12.5 | interfaces, matched by structure (4.3) |

So the core uses the *syntax* of the AI with the semantics of ParaSail. The strict parser already accepts `G (X).T`,
since `name '(' … ')'` is decided in the semantic phase (`Handle_Module_Instantiation`). No warning about the status of an
AI may be given for library files.

### Structural instances for users

For generics that are templates, this is the real AI, and independent of the conversion:

1. **Recognize** `G (…)` where `G` is a template: as a prefix, in a call, a renaming, a `use` clause, or as an actual.
   This has to happen in the *first* pass, since that is when instances are expanded and their declarations become visible.
2. **Identity.** A table from the template and the normalized actuals (renamings and unconstrained subtypes looked through, defaults
   added) to a hidden instance. `Vectors (Positive, Integer)` and `Vectors (Integer, Integer)` must differ.
3. **Place.** First only the library-level case: a hidden library unit, elaborated after the body of the generic. Then the nested
   case, just before the declaration with the first such name.
4. **Rules:** preelaborated, no `in out` formal objects, static actuals, no names in context clauses, no circularity.
5. **Compiled code.** Two files that name the same instance must agree on its name and merge the code (as with
   COMDAT), or it is compiled with the main program.
6. An entry in `psc-ada_issues.adb`. `build/make_ada_issues.py` reads the public index, so an AI with a placeholder number has to be
   entered by hand, and the script must tolerate it.

## 6. AI22-0idt-1

`Aliased_Objs (Desig_Type, Acc)` is the only core generic with a formal that another one determines, and only the
dialect's access types and their test use it. The parser gives all actuals of `Array_Types` itself. So the conversion does not need this AI.

It is still worth doing for `Unchecked_Deallocation (Name => P)` and `Generic_Array_Sort (Array_Type => A)`. The place is where
"Missing actual for generic formal" is reported, in `psc-trees-semantics-instances.adb`. An instance is expanded in the first pass, when
the actual's declaration can be looked up, but is not fully resolved. For arrays the hidden names `T@Comp` and `T@Index_N` (see
[subtype_bounds.md](subtype_bounds.md)) already denote what has to be inferred. For access types the designated subtype is the
operand of `Access_Values (…)`. Inference from formal subprograms needs overload resolution and should come later, if at all.

The third AI of the group, AI22-0igc-1 (inference from the actuals of a call), is what comes closest to the style in the bodies of
`aaa.a2i`, such as `Create (3, 7)` with the type taken from the context. Where strict name resolution does not find the
operation, name it in full instead.

## 7. Order of the conversion

A strict unit can use a dialect unit of the core today; the reverse was not tried. So convert from the **top of the dependences
downward**: units that no dialect unit uses come first, and `Countable`, `Univ_Integer` and `Countable_Ranges` last. At each step
the remaining `aaa.a2i` is loaded first, then the converted units.

| Step | Contents | Done when | Size |
|---|---|---|---|
| 0 | Within the dialect: add semicolons and `begin`, use `(…)` for indexing, rename `Range`, `Digits`, `Delta`; move the tests out; perhaps split off the dialect-only part (4.7) | all suites unchanged. No change to the front end | medium, mechanical |
| 1 | One predicate for core units (4.1); designators (4.4) | a test unit with quoted names and `T'First` | small |
| 2 | Core generics as modules, instance names in all places, interfaces as formals (4.2, 4.3) | the probes of section 3 are a test directory | medium |
| 3 | Types and values (4.5, 4.6) | the same for private types, null, results by reference | medium; the most uncertain |
| 4 | Convert the packages that serve strict Ada only: `Tasking`, `Procedural_Loops`, `Parallel_Loops`, `Tags`, `Type_Tags`, `Sample_Values`, `Controlled_Support`, `Stream_Support`, `Address_Values`, `Access_Values`, `Access_Constant_Values`, `Attributes` | all checks of section 8 | medium |
| 5 | **Trial of the hardest one:** `Array_Types`, then decide whether to go on | the same, and no loss of speed | medium |
| 6 | `Enums`, `Characters`, `Modulars`, `Fixeds`, `Floats`, `Integers`; `Standard` | the same | large |
| 7 | The rest: `Boolean`, `Ordering`, `Univ_*`, `Basic_Arrays`, `Intervals`, `Countable_Ranges`, the interfaces | `aaa.a2i` is empty, or holds only what the dialect needs | medium |
| 8 | Name and scripts: the file name `aaa.a2i` is known to `psc-syntax.adb`, `In_Library`, the Makefile, `a2xc.csh`, `ada_interp.csh`, `compiled.py` and the `test.sh` of many tests | nothing refers to the old name | small |
| A | AI22-0idt-1 for users (section 6) | tests; independent of all the others | small to medium |
| B | AI22-0sgi-1 for users (section 5) | tests; after step 2 | large |

Step 5 is the point of decision. If `Array_Types` can be converted without loss, so can the others. If not, steps 0 to 4 are
still useful by themselves, and the dialect parser remains for one file.

Steps 0, 4, 5, 6 and 7 touch `lib/aaa.a2i`, and steps 1 to 3 touch `ada_strict.y` and `psc-trees-semantics-static.adb`, which the work on
Ada 2022 features changes all the time. They should be done in a worktree of their own, or between two of those features.

## 8. Checks at each step

* The suites of all five languages, since the semantic phase is shared, and `testsuite/Ada2Y`.
* ACATS: a random sample and all of ACATS_2Y at each step; the full 4.2 suite at the end of steps 4, 5 and 7.
* Compiled code: `a2xc.csh -b3`, then `compiled.py` and `descriptors.py`. Names of modules must stay the same, or built-ins and type descriptors
  that are found by name break (`A2X.Core.Tasking.Lock`, `Array_Types` in `psc-interpreter-ada202x_builtins.adb`,
  `Access_Values` and others in the semantic phase). `-fold-case` is another way in which names can change.
* Time to start a trivial program. The library is parsed and analyzed in every run.
* Expected outputs that quote line numbers of `aaa.a2i`.

## 9. Risks

* **What the strict front end adds.** Range, length and null checks, hidden constants, finalization and default
  values are meant for user code. In the core they can cost time or, as with `"check_range"` within `Integers`, recurse. Core
  units probably need these switched off as a group; this is the main reason to try `Array_Types` early.
* **Sequential evaluation.** Expressions in strict Ada are sequential, and the dialect's are parallel. This should make the core
  faster rather than slower, but it changes the generated code of every operation.
* **Name lookup.** Strict units do not see `A2X.Core` directly. Either give core units an implicit `use A2X.Core, A2X.Containers`,
  or write full names. The first keeps the text readable, but `Integer`, `Boolean` and `Character` must then keep meaning those of `A2X.Core`.
* **Order of analysis.** The internal error for `Countable.Countable` shows that a strict core unit can be analyzed before the dialect unit that
  it depends on is complete.

## 10. Decisions

The first is made; the others are open.

1. **Library-only syntax: accepted by the user on 2026-12-29.** Quoted names, `T'First` designators, `aliased` results and `null` as a
   value are allowed in core units, and only there. The alternatives would have cost a second name for each of 236
   operations, or changes in the interpreter.
2. **Formal types that are interfaces** (4.3): keep `new Countable` with its ParaSail meaning (recommended), or mark it, for example with an aspect?
3. **Dialect-only packages** (4.7): convert them as well, move them to a file of their own (recommended), or wait until the `.a2x`
   files are gone?
4. **One file or many?** Recommended: files named as in `ada_rts` in a directory `lib/core`, still all loaded at the start. One file
   for the whole core is simpler to install, but spec and body of each unit are easier to find in files of their own.
5. **When do the AIs come?** Recommended: A at any time, B after step 2, so that both kinds of instance share the recognition of names.
