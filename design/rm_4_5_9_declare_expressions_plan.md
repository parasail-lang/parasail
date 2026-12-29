# Declare expressions in strict Ada (RM 4.5.9)

Plan of 2026-12-27, for `(declare X : constant T := E; begin X * X)`. The tests
are in `Tests_RM_4_5_9` of the ACATS_2Y repository: B459001, B459002, C459001 and
C459002, with objectives 4.5.9-1 to -24 and problems X1 to X3. "Progress" at the
end says what has been done.

Delta aggregates (`rm_4_3_4_delta_aggregates_plan.md`) are translated into the
construct that is built here, so this one is implemented first in spite of the
order in `ada_2022_gaps.md`, or at least its step 1.

## 1. What there is to build on

* The grammar accepts the syntax already, with any `decl_part`, and then reports
  "Not yet supported".
* **An expression with a scope of its own exists**: `For_Loop_Construct`, for
  quantified expressions and `'Reduce`. It has two regions, is copied by all the
  tree walkers, and its value can be resolved from the expected type
  (`Create_Map_Reduce_Expr_Interps`).
* It even has a `Prologue`, a list of declarations to be elaborated first. All
  the passes handle it, but nobody fills it in.
* At the end of a statement `Finalize_Scope` finalizes the objects that were
  registered in it, by their address.

## 2. Alternatives

| Way | Against it |
|---|---|
| Call of a local function, made by the parser | Needs the result type, which is only known when the expression is resolved; and a place to put the function: a default or a contract has none |
| Call of a lambda, `(lambda (X) -> X * X) (E)` | The type of each name is needed as well; a renaming would have to be a `ref` parameter; a frame for each evaluation |
| Substitute the initial values into the body | Evaluates them more than once |
| **A new kind of `For_Loop_Construct`** | None of these; the code is in line |

## 3. The construct

A new value `Declare_Expr` of `For_Loop_Kind_Enum`: the `Prologue` is elaborated,
and the `Loop_Body` evaluated, once. There are no iterators and no result
variable.

* **First pass.** The prologue belongs to `Loop_Param_Region`, not to the
  enclosing region, so that the names are local and can hide outer ones.
* **Second pass.** As for `Map_Reduce_Expr`: an interpretation for each type that
  the body can have, or for the expected type.
* **Statements in the prologue.** The passes treat the prologue as a list of
  statements, and a declaration is one. Delta aggregates use this.
* **Code generation.** Emit the prologue, then the body with the target of the
  whole expression.
* **Where the objects live.** The parts of an expression are evaluated into
  consecutive slots, since they may be the parameters of a call, and a slot is
  used again as soon as its value has been consumed. A controlled constant must stay until
  the end of the statement. So the declared objects count as finalizable
  temps (`Num_Finalizable_Temps`), which get their slots before the evaluation
  starts. If there are none (`Finalizable_Temp_Offset = 0`), the objects are put
  above the slot of the result, which must then be copied down.
* **In a loop** (a quantified expression, or a `while` condition) the same slot is
  used each time, so the objects have to be finalized after each evaluation.

## 4. Rules to check

| Rule | Paragraph | Where |
|---|---|---|
| Only objects and renamings | 3 | parser |
| A constant | 5 | parser |
| Not of a limited type | 5 | semantics |
| No renaming of a new limited object | 6 | semantics |
| No `aliased`, no anonymous access type, no `Access` or `Unchecked_Access` | 7 | parser, with a counter as for `Exits` |

A renaming of a value (`X : T renames F;`) stops with an internal error today,
also in a declarative part, as `ada_2022_gaps.md` says. Since a declare
expression often renames a value, that is fixed here, for both: if the name is not
that of an object, the renaming is treated as a constant.

## 5. Steps

1. The construct, for the interpreter: C459001 without contracts and renaming.
2. Renaming, contracts (`'Old` in a declare expression), defaults. All of C459001.
3. Controlled, class-wide and limited objects: C459002.
4. The rules: B459001 and B459002.
5. Our own tests in `testsuite/Ada2Y/declare_expressions`, whose output is
   compared with GNAT; all five suites; the ACATS; the notes.
6. Compiled code: C459001 with `a2xc.csh`. No new instruction is needed.

## 6. Risks

* `Map_Reduce_Expr` and the quantified expressions have code for each kind in
  about a dozen places. A `case` without `others` is found by the compiler, an
  `if Kind = ...` is not. The other languages use the same code.
* An expression is copied and resolved several times. Declarations in it have to be
  copied with it (`Unresolved_Copy`), each copy with regions of its own.
* Contracts are analyzed in a mode of their own (`Annotation_Mode`), which has not
  seen declarations.

## Progress

2026-12-27: steps 1 to 4 are done.

* C459001, C459002 and B459002 pass. B459001 misses 3 of its 14 errors, those
  about limited types: strict Ada does not keep track of limitedness
  (`ada_rts_notes.md`), here or elsewhere.
* A *renaming of a value* (a function result, conversion or slice) becomes
  a constant that has a copy. A slice of a variable is an alias according to the RM.
  Within a declare expression nothing can change the variable but a function
  with side effects; elsewhere it is reported as "Not yet supported".
* The declared objects are finalizable temporaries of the enclosing statement.
  A condition of an `if`, `while` or quantified expression finalizes its own as soon
  as the value is known. That was wrong before for any controlled temporary in
  such a place, and could overwrite one of another statement.
* An expression that contains a declare expression has to be copied with
  `Instances.Deep_Copy`, since `Copy_Tree` shares the regions. The bodies of lambdas
  (iterated array components) are copied in this way too, which also corrected
  a conditional expression in an iterated component ("Object not yet assigned
  a location").
* Our own tests: `testsuite/Ada2Y/declare_expressions` (same output as GNAT) and
  `declare_expression_errors`.
* Compiled code (`a2xc.csh`), 2026-12-27: C459001 passes. C459002 fails for the objects
  that are not finalized, which compiled code did not support then. An iterated
  component in a declare expression did not link: its function was not
  compiled, since the compiler finds nested operations through the symbols of the
  enclosing region, and a declare expression had none. It has one now.
