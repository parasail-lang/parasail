# Access-to-subprogram types: the remaining errors (RM 3.10, 3.10.2, 4.5.2)

Status: plan of 2026-12-31, approved on 2027-01-01 with the recommendations of section 7. Section 8 says what is done. The objectives and tests are in `ACATS_2Y/Tests_RM_3_10`: C3A0040, C3A0041, C3A0042, B3A0040 and B3A0041.
GNAT 16.2.0 agrees with all five; we fail all five.

## 1. What is wrong

Of 58 small programs, 21 give the same as GNAT. The others, by cause:

| | Case | We |
|---|---|---|
| a | `F = G`, `F /= G`, `F in G \| null`; also as part of a record or an array, of a formal private type, or of a private type | error, or an internal error (`dynamic.adb:12831`) for a record |
| b | `(if C then F'Access else null)`, or a function whose result is such an expression | error "does not resolve" |
| c | `F.all` as an actual subprogram of an instance, or renamed | error |
| d | `V := X` for an X of another type with the same profile; the same for parameters and return statements | accepted |
| e | Two subprograms that differ only in such types | error "conflicts with prior declaration" |
| f | A profile that is type conformant but not subtype conformant (`Positive` for `Integer`) | accepted |
| g | `'Access` of an unprotected subprogram for an access-to-protected type | accepted |
| h | A subprogram of a deeper level; the conversion of a parameter of an anonymous type | accepted. A call after the subprogram has been left uses a frame that no longer exists |
| i | `'Access` of a formal subprogram | accepted |
| j | Null exclusion in assignments, conversions, qualified expressions, results, components and membership tests | no check |
| k | `'Access` of a library subprogram that has only a body, and has parameters | error, also for calls |

## 2. Why

These types are the operation types of the engine ("func types"). They are compared by profile, and all named types with one profile have the same `U_Base_Type`. So there is
nothing that tells `Func` from `Other_Func` (d, e), and nothing to which a constraint like the null exclusion belongs (j). `Type_Decl_Action` in `static.adb` takes this path on purpose for `is new`.

## 3. Different types with the same structure

The engine has what is needed: `New_Type_Counter` tells types with the same structure apart, and `U_Base_Structure` leads to the one that they share. It is used for `type T is new S`.

* Each declaration of a named access-to-subprogram type in strict Ada gets a number of its own. An anonymous type keeps 0.
* The type descriptor comes from `U_Base_Structure`, so the code, the run-time library and compiled code should not change.
* `'Access`, `null`, a lambda expression and a value of an anonymous type have no type of their own. They match by profile, as now.
* A value of a named type matches only its own type, or an anonymous one: for a parameter `access function ...` any type with a conformant profile will do.
* A conversion between two such types is allowed if the profiles conform (4.6). It does nothing when the program runs, apart from the null check.

*Alternative, not recommended:* keep the types as they are, and compare the declared subtypes after an expression has been resolved, as is done for constraints. That finds (d), but
not (e), since overload resolution comes first; and it must look at every place where a value is assigned.

## 4. The other parts

* **Comparison (a).** Two values are equal if both the routine and the frame in which it is declared are the same. So two evaluations of `'Access` give equal
  values, as in GNAT. This needs a built-in comparison for operation types, and its use in the comparison of records and arrays. The
  lambda expression made for a protected subprogram is a new routine for each `'Access` in the source; 4.5.2 (13) allows that.
* **Conditional expressions (b).** The expected type is not used for the branches if it is an operation type and one of them is `null`.
* **Dereferences (c).** `F.all` becomes `F ()`, a call. The parser can replace the actual by an object and a lambda expression:
  the object is evaluated once, when the instance or the renaming is elaborated (8.5.4, 12.6).
* **Conformance (f, g, i).** Checks after the resolution of `'Access`, in `Strict_Ada`: subtypes that statically match, the convention, and a formal subprogram as the prefix.
* **Accessibility (h).** A static check: the level of the subprogram must not be deeper than that of the type (3.10.2 (32)). The level is the number of enclosing subprograms, blocks and task
  bodies. A parameter of an anonymous type has a level that is deeper than any (3.10.2 (13)). The body of a generic unit has a rule of its own.
* **Null exclusion (j).** The subtype needs a check like that of `T@Checked_Access` for access-to-object subtypes; `Strict_Ada.Checked` is called in many of the right places already.
* **Library subprograms (k).** A body without a declaration must declare the subprogram for other units. This does not depend on the rest.

## 5. Steps

Each with a commit, all Ada2Y and ACATS_2Y tests, and a sample of the ACATS.

1. Comparison (a), and conditional expressions (b).
2. Null exclusions (j). C3A0041.
3. Dereferences (c).
4. Different types (d, e), and conversions. C3A0040, C3A0042.
5. Conformance (f, g, i). B3A0040.
6. Accessibility (h). B3A0041.
7. Library subprograms (k).
8. Full checks with compiled code; notes.

## 6. Risks

* **Generic units and containers.** An instance with a named type as the actual type must still accept `'Access` and values of it everywhere. The type of a formal
  parameter and that of the actual are then compared by number.
* **The run-time library** may pass values of one type where another is expected; such code must be corrected. The library in the dialect (`aaa.a2i`) is not concerned, since only strict Ada
  gives numbers.
* **New errors** for programs that were accepted wrongly. Some tests of ours may be among them, if they were not compared with GNAT.
* Steps 4 and 6 are the large ones. Steps 1 to 3 help legal programs and do not depend on them.

## 7. Questions

1. **A number for each type, or a check after resolution** (section 3)? *Recommended:* the number, since it also allows overloading.
2. **Accessibility:** static checks for access-to-subprogram types only, or for access-to-object types as well (17 B tests of the ACATS, B3A2002 to B3A2018, fail, most for that reason)? *Recommended:*
   only access-to-subprogram types here, since a violation leads to a call with a frame that no longer exists. Objects are a project of their own.
3. **Order:** steps 1 to 3 first, as proposed, or the legality rules first? *Recommended:* as proposed.

## 8. Progress and notes

**Step 1, comparisons and conditional expressions**, done 2027-01-01. C3A0040 passes, and C3A0010, C93005C and C93005E of the ACATS 4.2.

* A value of these types is an `Operation_Descriptor` at run time, which the built-in `#structural_compare` compares as it should: the routine, and the frame in which it is declared. So
  no new built-in operation was needed. `=` is replaced by a call in `A2X.Core.Operation_Values` (`Compare_Operations` in `Strict_Ada`) if no `"="` is found for the operands.
* A component can be of a type without a name, since types with one profile are shared. The instance is then made with `Type_Reference`, an identifier whose type is known already.
* (b) was less general than the plan says: a conditional expression failed only if its first branch is `X'Access` and no other branch has a type. It now takes the expected type.
* Left for step 4: a user-defined `"="` is not made visible by `use type`; `=` of a limited private type is accepted if the full type is an access-to-subprogram type.
* Not specific to these types: `X = P.A` is accepted without a use clause for `P`, the package that declares the type.

**Step 2, null exclusions**, done 2027-01-01. C3A0041 passes. The checks are for all access types, since access-to-object types had none of them either.

* A value is checked where it is assigned, converted, qualified, returned, passed, or given to an object, a component or a formal object, and in membership tests (`Checked_For_Mark` and
  `Checked_For_Object` in `Strict_Ada`, and `Exclusion_Check` in `aaa.a2i`). There is no check for `X'Access`, an allocator, and other values that cannot be null.
* The subtype `not null T` without a name has a hidden symbol, which is made once for each `T` (`With_Null_Exclusion`), so that the code for constraints can be used for it.
* An `out` or `in out` parameter of such a subtype is checked when it is copied back. Absent components of variants, and the default values that stand for `<>`, are not checked.
* Two older errors are corrected: a stack overflow for `P : access Integer := N`, where `N` is of a named type; and an internal error for a positional `One'Access` in an aggregate with discriminants.
* *Known limit:* an object or a component of an anonymous type `not null access ...` without an initial value is not checked.
* Three errors of GNAT are described in `GNAT_Issues_RM_3_10_Null_Exclusions.md` and `GNAT_Issues_Discriminant_Image_Bug_Box.md` in `ACATS_2Y/Tests_RM_3_10`.

**Step 3, dereferences**, done 2027-01-01. `F.all` can be renamed as a subprogram, also to complete a declaration, and can be the actual for a formal subprogram.

* `Instances.Renaming_Of_Dereference` makes three declarations: an access type with the profile of the new subprogram, a constant of this type, excluding null, with the value of `F`, and the subprogram, which calls
  the constant. So `F` is evaluated once (8.5.4 (8.1)) and null raises Constraint_Error there.
* The new type is a named one with the same profile as that of `F`: step 4 must go on allowing this.
* GNAT stops with a bug box if `F` is a function call (`renames Get.all`), see `GNAT_Issues_Renamed_Dereference_Of_Call.md`.

**Step 4, different types**, done 2027-01-01. C3A0040 and C3A0042 pass. Each declaration of a type gets its number (`Is_New_Type` in `ada_strict.y`, `Type_Decl_Action`), so overloading works as well.

* Anonymous types have no number and match by profile. They accept any type with the same profile (RM 8.6 (25.2/3)); the other way a conversion is needed, which GNAT does not demand. `P.all'Access` has
  the type that the context expects, and so has the body of a loop with a procedural iterator, which is a lambda expression (`Has_No_Own_Type`).
* `Substitute_Actuals` must leave a numbered type alone, except one that is inherited by a derived type (`Originating_Type`).
* A tree that is analyzed twice must be as it was in the source: `Unresolved_Copy` restores the prefix of `Pkg.Op (...)` from `Expanded_Name`, a new component of `Invocation.Tree`.
* A profile that mentions `access T` while `T` is incomplete made a second instance of `Access_Values` for it, and the two did not match. `Same_Nested_Type` compares them by their actual types.
* Two older gaps, for all types: `P.F`, with `F` inherited without parameters by a type derived in the same package, and `F (X)`, where `F` has no parameters and returns an access-to-subprogram value.
* Messages now give the name of such a type, not its profile.
* *Known limits:* the message for `X : not null T := B`, with `B` of another type, is about an internal operation. `F (X)` of the kind above is not recognized if another `F` with parameters is declared in
  the same region.
* Two errors of GNAT: `GNAT_Issues_Access_To_Subprogram_Types_Mixed.md`.

**Steps 5 and 6, conformance and accessibility**, done 2027-01-01. B3A0040 and B3A0041 pass. The rules are in `PSC.Trees.Semantics.Access_Rules`.

* They are checked when an expression has been resolved (`Check_Resolved`, called by `Resolve_Expression`), for all parts of it. The name of a subprogram is its access value, so `Note_Access` records, by position,
  which names are prefixes of `'Access`. `Find_Interp_Of_Type` copies such a name and records the expected type in the copy, since it was known only for the whole expression.
* *Conformance:* `P'Access` and conversions, also implicit ones, need a subtype conformant profile (`Actual_Types.Are_Subtype_Conformant`), now also with regard to null exclusions of the parameters' subtypes.
  `'Access` is not allowed for formal subprograms, for enumeration literals and predefined operators, also renamed ones, nor for a subprogram that is local to a protected body. A protected subprogram needs
  an access-to-protected-subprogram type, and the other way around.
* *Accessibility:* a level is the number of bodies (not of packages) and blocks around a declaration, and is taken from the regions of the symbols. A derived type has the level of its ancestor, an access parameter a
  level deeper than any other, and a protected subprogram that of the object. In a generic body the type must be declared in the generic unit, too. Bodies of instances are not checked again.
* GNAT's `'Unrestricted_Access` is not checked; the parser notes where it is (`Note_Unrestricted_Access`).
* `'Access` works now for an operation that a type extension inherits (`Inherited_Access` makes a lambda expression that calls it), and for an operator declared by the user.
* Two older errors are corrected: an internal error for a discriminant of an anonymous access-to-subprogram type, and `procedure P (X : Integer) renames Put`, which was ambiguous with an internal operation of `aaa.a2i`.
* *Known limits:* the aspect and the pragma `Convention` are ignored, so a difference in convention is not an error. Neither is `'Access` of a function that is completed by renaming a predefined operator, nor
  a difference between two subtypes with the same constraint that is not static. There is no accessibility check at run time, which would be needed in the body of an instance for a formal access type.
* Errors of GNAT: eight illegal uses that it accepts, a legal one that it rejects, and a bug box, see `GNAT_Issues_Access_To_Subprogram_Conformance.md`.

**Step 7, library subprograms**, done 2027-01-01. Not only `'Access`, but any call failed for a library subprogram with parameters that has only a body, since bodies are analyzed after all declarations.

* `Take_Needed_Units` in `PSC.Trees.Semantics.Library_Units` adds a declaration for such a body if another unit names it in a with clause (RM 10.1.4 (4)). The contract moves to the declaration.
* The topic `library_bodies` of Ada2Y tests this.
