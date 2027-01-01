# Pre and Post of access-to-subprogram types and formal subprograms in strict Ada (RM 6.1.1)

Item 14 of `ada_2022_gaps.md`. **Done on 2026-12-31**, with both recommendations of section 6; section 7 says what differs from the plan and what is
left. The text before it is the plan as it was written, so "today" there means before the implementation.

    type Updater is access procedure (Value : in out Integer; By : Integer := 2)
      with Pre => By > 0, Post => Value >= Value'Old;

    generic
       with function Join (Left, Right : Item) return Item
         with Post => Join'Result /= Bad;

A call through a value of `Updater`, or of the formal subprogram `Join`, makes these checks in addition to those of the subprogram that is called
(6.1.1 (40/5, 41/5)). For access types only the type of the called value counts: after a conversion it is the target type (40.b).

| Tests (`Tests_RM_6_1_1` in ACATS_2Y) | Today |
|---|---|
| ACATS 4.2 | None for these uses |
| New: C611050 (access types) | Rejected, since `P.all'Access` is not supported. Without that, no check is made |
| New: C611051 (access to protected subprograms) | Rejected, since `'Access` of a protected subprogram is not supported |
| New: C611052 (formal subprograms) | Rejected ("ambiguous", see step 1). Without that, no check is made |
| New: B611050 (legality) | Missed 13 of 20, no extra errors |

There are 34 objectives. GNAT 15.1.2 and 16.2.0 fail only one point of C611050, the assertion policy, and pass C611051. They crash with C611052 and miss errors in
formal subprograms; see `GNAT_Issues_RM_6_1_1_Access_And_Formal_Contracts.md` there.

## 1. Errors found by the tests that have nothing to do with contracts

Small programs, compared with GNAT 16.2.0:

| | What happens | Example |
|---|---|---|
| a | A subprogram of a library package that uses a variable of the package raises `Constraint_Error` ("access check failed"), if it is called as the actual subprogram of an instance that is declared in a procedure | `package I is new P0.Op (Integer, P0.Add);` |
| b | A call through a null value overflows the stack, instead of raising `Constraint_Error` | `V : M; ... V (0)` |
| c | So does a call through an `in out` parameter | `procedure P (G : in out M) is ... G (0)` |
| d | A call through a value of a derived access-to-subprogram type is rejected, without any message | `type D is new M;` |
| e | A formal subprogram that hides a subprogram with the same profile is "ambiguous" as an actual | see C611052, `Outer` |
| f | `P.all'Access` is not supported | |
| g | A renaming as body in the private part of a generic package "has same signature as" its declaration | `procedure Q1 (...) renames Q;` |
| h | `'Access` of a protected subprogram (in the list of gaps already) | question 2 |

(a) is the most serious one, since it concerns ordinary programs.

## 2. Approach for access types

The implementation note 40.a describes it: a call is equivalent to that of "a notional wrapper subprogram which has the Pre and Post aspects and the profile of
the access-to-subprogram type and whose body contains only a call to the designated subprogram".

**Parser.** For a type with `Pre` or `Post`, it declares a hidden subprogram next to the type, named like `Updater@Call`, with the value as an additional
first parameter:

    procedure Updater@Call (@Target : Updater; Value : in out Integer; By : Integer := 2)
      with Pre => By > 0, Post => Value >= Value'Old is
    begin
       @Target (Value, By);        --  without checks of the type
    end;

The names, the defaults, `'Old`, `Updater'Result`, the assertion policy, and the order of the checks and of copying back then follow from what exists for
subprograms. The null check comes first, as part of the precondition.

**Semantic phase.** Where a call through an access value is recognized (`Is_Subprogram_Value` in `static.adb`, and the separate paths for formal parameters and for
`P.all` without parameters), the type of the prefix is looked up. If it has such a subprogram, then the call becomes `Updater@Call (P, ...)`. A flag
`Has_Access_Contracts` says that the program has such a type, so that others pay nothing.

| Alternative | |
|---|---|
| A hidden subprogram that is called, as above | Conversions need no work, since the type at the call decides. **Recommended** |
| A new value when `'Access` is evaluated or a value is converted, which has the checks | Conversion would have to remove them again; `"="` of access values would change |
| Checks in the instruction for indirect calls | A change of the interpreter and of the compiler, for the same result |

A trial with the wrappers written by hand gave the results that GNAT gives with the aspects. The one exception is a null value, for which the precondition came first.

## 3. Approach for formal subprograms

In an instance, a formal subprogram is a renaming of the actual one, or, for an operator and some others, a body that calls it (`Make_Body_Of_Renaming`). With
`Pre` or `Post` it always gets the body, and keeps its aspects. The calls in the instance, and renamings of the formal subprogram (41.b), then have the checks. The same
is done for the default `null` and for shared instances (`A2XI_SHARE=all`), whose wrappers for the actual subprograms exist already.

The expressions are checked in the generic unit itself, not only in instances, as B611050 requires. `Pre` and `Post` of a formal abstract subprogram become errors (9/3).

## 4. Steps, with a commit after each

1. **Errors a to g** of section 1, with a topic of Ada2Y for each area; at least (a) and (b) get a sample of ACATS 4.2 of their own.
2. **Formal subprograms**: C611052, and its part of B611050.
3. **Access types**: the hidden subprograms and calls with names of all kinds: C611050.
4. **Legality**: the rest of B611050; `Global` and `Nonblocking` of the type still apply to the call, not to the hidden subprogram.
5. **Access to protected subprograms**, if question 2 is answered so: C611051.
6. The table of aspects (no more warnings), notes, and the round of checks.

New topics in Ada2Y: `access_type_contracts`, `formal_contracts`, and `access_type_contract_errors`. After each step: all of Ada2Y and ACATS_2Y, and a random sample of ACATS 4.2.
**After step 6, the full ACATS, the six language suites and compiled code**: they have not run since item 12, and steps 1 and 2 change calls and instances in general.

## 5. Risks

* *Programs that run today can fail*, since the aspects had no effect.
* *The type of a prefix.* A name like `F (1) (2)` or `T (I).Field (X)` can be overloaded, and its type is needed before the call is resolved. If it isn't found, the
  check would be missing silently; so the front end should report this, at least in the tests.
* *Step 1 (a)* is in the way that the interpreter finds the variables of a package. It may take longer than the contracts themselves; if so, I stop and say so.
* *Conflict checks* (9.10.1) and `Nonblocking` look at calls through access values. The rewritten call must not hide them.

## 6. Questions for the user

1. **Derived access types.** With `type New_Func is new Func;`, does `New_Func` have the `Pre` of `Func`? By RM 13.1 (15.1/5) "unless specified, an operational aspect is not
   inherited", and 6.1.1 doesn't specify it. GNAT makes the check. It is problem W1 for the ARG. *Recommended:* follow the RM, so no check, with a warning at the derived
   type that its parent has contracts which are not inherited. The alternative is to do as GNAT does.
2. **`'Access` of a protected subprogram** is an older gap, but without it C611051 can't pass. *Recommended:* include it as step 5, since such types are the usual way to
   pass an operation of a protected object to other code. It needs a value that contains the protected object, which a hidden local subprogram can provide. The alternative
   is to leave it in the list of gaps.

Formal access types (`type F is access procedure with Pre => ...` as a generic parameter) stay as they are: the RM is not clear about them (W2).

## 7. As implemented

**Answers to the questions:** a derived access type does not inherit the aspects, and a warning says so; `'Access` of a protected subprogram was included.

**Errors a to g.** Two were wider than the plan says:

* (a) concerned every local renaming of a subprogram of a library package, not only actual subprograms (`Package_Of_Renamed` in `dynamic.adb`).
* (e) was part of a serious error: a subprogram that is directly visible did not hide one with the same profile from a use clause, or from an outer
  declarative region. Such a call was silently a call of the wrong subprogram, or ambiguous. `Hides` and `View_Region` in `static.adb` follow RM 8.3 and 8.4 (11) now.
  Hiding of a *name* needs matching profiles too: without that, `for E of Get loop` lost the function `Get` because of `Ada.Text_IO.Get`.
  The full ACATS at the end showed three more cases, which are in `testsuite/Ada2Y/access_to_subprogram`:
  * The name of an actual subprogram, or that of the default `<>`, must be looked up at the place of the instance, though the declaration or
    the body that is made for the formal subprogram is within the instance (`View_From` in `static.adb`; CC3607B).
  * `Compare_Interps` preferred the operation found in the type of a parameter or result to one with the same profile in an inner scope, which
    hides it (`Hides_Primitive`; not for `Obj.Op`, which denotes the operation of the type). This error was older: the wrong function was called without a message, also for operators.
  * A membership test uses the primitive equality of a limited array type (4.5.2 (28.1/5); C452005, C452006). This was lost with 654626f.

**Formal subprograms.** `Add_Contracts` in `ada_strict.y` keeps the contract in the declaration, and `Bind` in `instances.adb` gives the formal subprogram a body
that calls the actual one. Shared instances (`A2XI_SHARE=all`) give the same results.

**Access types.** `Declare_Checked_Call` in `ada_strict.y` declares `T@Call`. In the semantic phase, `Strict_Ada.Checked_Call` makes the call of it. The type of
the prefix comes from `Strict_Ada.Value_Subtype`, which follows components, dereferences, conversions and results of functions. If overloaded functions
make that ambiguous, the call of the function is resolved first (`Subprogram_Value_Type` in `static.adb`). `testsuite/Ada2Y/access_type_contracts/names.adb` has 24 kinds
of names. `T@Call` has the aspects `Global` and `Nonblocking` of the type.

**Legality.** `Check_Contracts` in the parser reports `'Old` and `'Result` where they are not allowed, also for ordinary subprograms and entries: `'Result` in a
precondition was only a warning, and `Post => F'Result > 0` was accepted for a procedure or for another function. The other errors in contracts are found at the end
of the second pass (`Analyze_Contracts`), and for a generic unit when the unit itself is checked. Before, they were found only if there were no other errors, and in
generic units only if there was an instance.

**`'Access` of protected subprograms.** `Strict_Ada.Protected_Access` makes a lambda expression that calls the operation. It is evaluated in the frame where
`'Access` is, and names the object again. So the prefix must be an object at library level or in the same subprogram, a component of one, or designated by a constant.
Other prefixes give the error "not supported yet".

If the object is at library level, then the value can be used after the subprogram that contains `'Access` has returned. So the lambda expression must not refer
to the frame of that subprogram: `Is_Independent` in the tree says so, and `Operation_Action` in `dynamic.adb` handles it like an operation of the package around
it, or like a library subprogram if there is no package. The first version used the frame. The interpreter usually gave the right result by luck, since the storage
still had the old contents, but could also loop forever; compiled code raised `Storage_Error`. The comparison of compiled code found this
(`testsuite/Ada2Y/access_to_protected/values.adb` and `kept.adb`).

### Not done

* `'Access` of a protected subprogram of an object of an enclosing subprogram, or designated by a variable (C3A0027, C3A0029), and as the default of a parameter in
  the package of the protected object (C3A0018).
* `type D is new T with Pre => ...` for an access-to-subprogram type T is rejected, since the parser does not know what T is.
* `G (0)`, where G is a function without parameters whose result is an access-to-procedure value; `G.all (0)` works.
* Elementary parameters are passed by reference, so a variable keeps its new value if the postcondition fails, or if any exception ends the call (C611053). This holds
  for all subprograms. See section 4 of `ada_2022_gaps.md`.

**Higher-order profiles.** `type Fold is access function (F : Func; N : Integer) return Integer`, where `Func` is also an access-to-subprogram type, gave a stack
overflow when it was called or when a subprogram had such a profile (C410001), since `Substitute_Actuals` copied the func type without need.
