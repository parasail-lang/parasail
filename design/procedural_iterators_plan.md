# Procedural iterators in strict Ada (RM 5.5.3)

Plan of 2026-12-26, for `for (H, T) of Each_Reading (Today) loop`, the aspects
`Allows_Exit` and `Parallel_Iterator`, and the rules that go with them. The
text is that of the Ada 202Y AARM (Draft 5); the feature was added by
AI12-0189-1. "Progress" at the end says what has been done.

The checks are the tests `b553001` to `b553005` and `c553001` to `c553006`,
written in a separate session, with their objectives (5.5.3-1 to -46) and the
list of problems in the wording (I1 to I16). They are not in this repository.

## 1. What there is to build on

* **An anonymous access-to-procedure parameter is already a function type.**
  The parser makes `Process : access procedure (N : Integer)` a parameter
  whose type is a `Proc_Type_Specifier`. The engine's lambda can be passed for
  such a parameter, and the types of its own parameters are taken from that
  type (`Create_Lambda_Expression_Interp`). That is just what a loop body
  needs, since `for (H, T) of ...` does not give the types.
* **Leaving code without running its handlers** exists too: the abortable part
  of `select ... then abort` is run by `Tasking.Run`, unwound by
  `Raised_In_Program`, and `Wait_For_Threads` skips the handlers while
  `Is_Aborting` is set, but still finalizes. An `exit` out of a procedural
  iterator has to do the same.
* The parser knows, when it reduces a loop, which `exit`, `return`, `goto`
  and `requeue` statements are in it (`Exits`, `Marks`), and whether they
  leave it.
* The aspects of a subprogram are kept with its tree, as an annotation, but
  nobody reads them.

## 2. Translation

    Search:
    for (H, T) of Each_From (First => F (H)) when T > 0 loop
       ...  exit Search;  ...  return T;  ...
    end loop Search;

becomes

    declare
       Leave@1  : Integer := 0;
       Token@1  : Integer := New_Token;
       Result@1 : <type of the enclosing function>;    -- if it is needed
       procedure Loop@1 is
       begin
          Each_From (First => F (H),
                     <last parameter> => lambda (H, T) ->
                        if T > 0 then
                           ...  Leave@1 := 1;  Leave (Token@1);  ...
                           Result@1 := T; Leave@1 := 2; Leave (Token@1); ...
                        end if);
       end Loop@1;
    begin
       Run (Loop@1, Token@1);
       if Leave@1 = 1 then exit Search'; elsif Leave@1 = 2 then
          return Result@1; end if;
    end;

* If no statement leaves the loop, which is the usual case, only the call is
  left, so it costs no more than a call.
* The statements that leave the loop are **moved behind the call**. If this
  loop is itself in another procedural iterator, they are then found by that
  one, and moved again. So any depth works without a special case, and so does
  the check that *each* of the loops may be left (B553003).
* `goto` is already an assignment and an `exit` by the time the loop is seen,
  and `requeue` a call and a `return`.
* `Leave` raises an occurrence that no handler sees, not even `others`. It
  belongs to one execution of one loop (the token), so recursion works.

**The last parameter.** Without a `<>` the loop body goes to the last formal
parameter, which is not known before the call is resolved. The parser gives
the operand a special name that means "the last parameter", and the matching
of actual and formal parameters understands it. So overload resolution
works as usual, and picks the procedure `Iterate` of a container rather than
the function.

**Modes.** The parameters of the lambda get the modes of the type, not only its
types. If the loop has a `formal_part`, it is compared with the type after
the call is resolved (mode conformance), and otherwise ignored (I7).

## 3. Rules to check

By the parser: two `<>`; an `accept` for an entry declared outside the loop.

By the semantic phase, when the call is resolved:

| Rule | Paragraph |
|---|---|
| The name denotes a procedure, or an entry renamed as one | 9 |
| An access value needs an actual parameter part | 9 |
| Box parameter: anonymous access-to-procedure type, with parameters | 12, 13 |
| `formal_part` conforms; number of names is right | 13 |
| An abstract procedure is only called if it dispatches | 14 |
| `parallel` if and only if `Parallel_Iterator` | 23 |
| Statements that leave the loop need `Allows_Exit` | 25 |

For the aspects themselves: exactly one parameter of an anonymous
access-to-subprogram type (17); static values (18, 20); not both (21); an entry
never allows exit (18); an overriding keeps what it overrides promised (22);
`P'Access` passed to a `Parallel_Iterator` needs `Parallel_Calls` (24).

**Where the wording is unclear** (see the problem list) the simplest reading
that the tests allow is taken: the aspects are inherited from a parent type
as well as from progenitors (I3); they are False for a formal subprogram and
for a dereference (I2); exceptions raised in the loop do reach the handlers of
the iterating procedure (I5).

**Bounded errors** (28, 29): not detected. The loop body is just executed.

## 4. Library

`Allows_Exit` on the `Iterate` procedures of the containers. Test C553004 also
needs two units that are missing: `Ada.Environment_Variables` and
`Ada.Containers.Multiway_Trees`. ACATS 4.2 has 3 and 5 tests that stop for lack
of them.

## 5. Steps

Each step ends with its tests, the strict Ada tests, the notes, and a commit.

1. **Loops that are not left**: grammar, translation without `Leave`, the
   last parameter, modes, filters, `parallel`. Tests C553001 and C553005;
   C553002 except for what is missing elsewhere.
2. **Leaving the loop**: the run-time operation, and `exit`, `return`,
   `goto`, `requeue`. C553003, C553006.
3. **Entries renamed as procedures**, which strict Ada did not have at all,
   and whatever else C553002 shows.
4. **The rules**: aspects and errors. B553001 to B553005.
5. **Library**: the aspects, environment variables, multiway trees. C553004.
6. **Compiled code**: the same programs with `a2xc.csh`.

## 6. Risks

* The body of a lambda is analyzed when the call is resolved, once for each
  candidate, on a copy. Declarations inside a loop body (blocks, nested
  subprograms, packages, tasks) have not been tried in a lambda before.
* The interpretation of a loop body may be reported twice if there are two
  candidates.
* Statements in a lambda run in a frame of their own, so a loop body has an
  up-level reference for each variable of the enclosing subprogram. That is
  slower than an ordinary loop, as in any implementation without inlining.

## Progress

**Steps 1 to 3 are done** (2026-12-26): C553001, C553002, C553003, C553005 and
C553006 pass. Our own tests are in `testsuite/Ada2Y/procedural_iterators`. GNAT
does not know this syntax, so the expected output was checked by hand.

What differs from the plan, or was learned:

* The lambda is copied *without* its semantic information for each candidate
  procedure (`Instances.Copy_Unanalyzed`). `Substitute_In_Tree`, which other
  lambdas use, keeps some of it, and that is wrong for statements.
* `"<>last"` is the name of the operand for a loop without a box. See
  `Canonicalize_Operand_List`.
* A return statement in the loop first evaluates and assigns its value
  (`Control_Stmt.Only_Assigns`), then leaves the loop; the `return` behind the
  call has no value.
* `Leave` raises an occurrence with a negative number, minus the token.
  `Is_Leaving_Loop` in the interpreter recognizes it, so that `others` doesn't.
* `for (X) of Choice.all loop` needs a call around the dereference, which is
  itself a call of `"deref"` in the tree.
* Renaming an entry or a protected subprogram gives a procedure whose body
  makes the call (`Make_Body_Of_Renaming`).

Problems that had nothing to do with loops, now fixed:

* Null procedures of an interface were not inherited by a type that has the
  interface as a progenitor other than its parent.
  `Strict_Ada.Inherited_Interface_Operations` declares them.
* `Obj.Op (X)`, with `X` of a scalar subtype with bounds of its own, compared
  `X` with the wrong formal parameter (`With_Copy_Back`).
* A protected operation with a parameter of an anonymous
  access-to-subprogram type raised `Constraint_Error` in the compiler.
* `Operation.Set_Nth_Operand` changed too many operands: two `return`s were
  missing.

**Step 4 is done**: `PSC.Trees.Semantics.Loop_Rules` has the checks, called when
a procedure call has been resolved and when a subprogram is declared. B553001,
B553002, B553003 and B553005 pass. B553004 passes since 2026-12-29, when protected
types could implement an interface (`rm_3_9_4_synchronized_interfaces_plan.md`);
before that, only that type was wrong. Our own tests of mistakes are
in `testsuite/Ada2Y/procedural_iterator_errors`.

* The parser keeps the aspects that matter in `Operation.Tree.Aspects`, with the
  value as an unanalyzed tree. `Static_Boolean` evaluates it without resolving
  it: constants, comparisons of integers, and logical operators.
* The call of a loop may resolve to the *body* of the iterating procedure, which
  has no aspects, so `Has_Aspect` first goes to its declaration.
* An abstract procedure that isn't primitive for any type is now accepted in
  strict Ada, as it should be.

**Step 5 is done**: C553004 passes, so all of the run-time tests do.

* `Iterate` and `Reverse_Iterate` of the containers have `Allows_Exit`.
* New units: `Ada.Containers.Multiway_Trees` (the operations of Ada 2012, not
  those of Ada 2022 with both a tree and a cursor, nor `Stable`),
  `Ada.Containers.Indefinite_Multiway_Trees` and `Ada.Environment_Variables`.
  The tests in `testsuite/Ada2Y/library` print the same as with GNAT.
* `"<>last"` can be the same parameter as a named one of a candidate that isn't
  the right one, as for the function `Iterate_Children`. That is no error.

**Step 6 is done**: compiled with `a2xc.csh -O2`, `basics` and `parallel_loop`
print the same as interpreted. The two others differed only because of what
compiled code did not have then: finalization (`leaving`), and arrays in protected
objects (the lines of `Store` in `kinds`). They are the same since 2026-12-28.
