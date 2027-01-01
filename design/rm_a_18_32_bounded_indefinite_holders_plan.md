# Ada.Containers.Bounded_Indefinite_Holders in strict Ada (RM A.18.32)

See `ada_2022_gaps.md`. Plan of 2026-12-31, for review.

    package Shapes is new Ada.Containers.Bounded_Indefinite_Holders
      (Shape'Class, Max_Element_Size_In_Storage_Elements => 100);

The package was added in Ada 2022 (AI12-0254-1). It is `Indefinite_Holders` with one more parameter, and To_Holder and
Replace_Element raise `Program_Error` if `New_Item'Size` is larger than the maximum. We have `Indefinite_Holders` with all
operations of Ada 2022, but not this unit.

The 16 objectives and five tests are in `Tests_RM_A_18_32` of ACATS_2Y. The prototype is a copy of `Indefinite_Holders` with
the parameter and the check, eight lines.

| Test | Prototype | GNAT 16.2.0 |
|---|---|---|
| CXAI042 (operations) | passes | not compiled: three operations of Ada 2022 are missing |
| CXAI043 (size) | not compiled, see 2.2 | fails: an element of exactly the maximum is rejected |
| CXAI044 (finalization) | passes | passes |
| CXAI045 (streams, also with `Indefinite_Holders`) | passes | fails |
| BXAI010 (legality), 10 errors | misses 2, see 2.3 | reports all, but rejects two correct instances |

## 1. The package

`build/make_bounded_containers.py` makes it from `Indefinite_Holders`, as the other bounded containers. Differences from those:
there is no capacity, so no discriminant, no `Input` and `Output` of its own and no `Capacity_Error`; and it is not `Pure`, for
A.18.32 (2/5) changes nothing there. There are no preconditions in our containers; the check is in the body
of `Replace_Element`, which `To_Holder` calls, after the check for tampering.

The elements are allocated, as in the other bounded containers. The advice not to do so (15/5) cannot be followed: an
object of the virtual machine has no room for a value whose size is only known at run time. Move and Swap exchange pointers.

## 2. What the front end lacks

### 2.1 The size of records and of class-wide objects

| | Now | GNAT |
|---|---|---|
| record with 3 Integer | 192 | 96 |
| record with that record, `String (1 .. 80)`, and 5 of those records | 192 | 1216 |
| record with a discriminant N = 50 and `String (1 .. N)` | 128 | 448 |
| object of `Root'Class` that contains a `String (1 .. 200)` | 64 | 1728 |

`Representation_Attribute` in `Strict_Ada` counts 64 bits for each component, whatever it is, and only those of the root for a
class-wide type. So the check would accept nearly everything. The rules wanted:

* The size of a record is the sum of the sizes of its components, each at least 64 bits: a scalar, an access value or a value of a type of the
  dialect takes a word, an array its length times the component size, rounded up to words, a record its own size.
* For an object X with discriminants, `X.C'Size` is used for each component C, and only for components that exist, as
  `Components_Text` does for images.
* For a type with discriminants and no object, as now for the components that depend on one: 64 bits. All variants are counted.
* `T'Max_Size_In_Storage_Elements` follows from the same sum.
* For a class-wide object, only the object knows its size. The parser gives each tagged type a hidden operation, as `@Image_Text`
  for `X'Image`; it is only copied into the module of the type if the program needs the size of a class-wide object. The
  tag itself is not counted.

A run-time function that reads the type descriptor would be the alternative for class-wide objects. It has no way to tell a `String` from an
array of `Integer`, whose component sizes differ (8 and 64 bits), nor does it know `Component_Size`. So the hidden operation is better.

### 2.2 The size of an array with `Component_Size`

    Y'Size > Max * 8   --  Max : Storage_Count; Y : Bytes, with Component_Size => 8

is not resolved, though it is without `Component_Size`. The size is then `Y'Length` times the hidden constant for the aspect.
This stops CXAI043.

### 2.3 Legality

BXAI010 misses two errors. Both are general, and neither concerns this package:

* A conversion between unrelated composite types, `A (V)`, is accepted, also for tagged types (4.6 (24.13 to 24.20)); so is a conversion from
  a scalar type to a record type.
* None of the rules for preelaborated units is checked (10.2.1 (5 to 10)), so neither is `Preelaborable_Initialization`.

The aspect `Preelaborable_Initialization => Element_Type'Preelaborable_Initialization` is accepted without effect; the
attribute itself came with `rm_10_2_1_preelaboration_plan.md`.

Also found with GNAT's help: the default `is <>` for `"="` is found for a private type of another package without a use
clause (12.6 (10), 8.4).

## 3. Consequences for users

`Integer` has 64 bits here, and each component of a record takes a word. So a maximum that was computed for GNAT, for example 16 for
a record with four components of type `Integer`, is too small here, and `Program_Error` is raised. Programs that use
`T'Max_Size_In_Storage_Elements` or `T'Size / System.Storage_Unit` work.

`T'Size` changes for records that have arrays or records as components. It can only grow.

## 4. Risks

* A record size that was a literal becomes an expression if a component is an array with bounds that are not static. `T'Size` is then not static,
  as before for the array itself. Static expressions and representation clauses that use `T'Size` must still work.
* About 150 C tests of ACATS 4.2 use `'Size`. They are run after step 1.
* The hidden operation costs time in programs with many tagged types. It is only made if needed; to be measured, as for images.

## 5. Steps, one commit each

| Step | Contents | State |
|---|---|---|
| 1 | Sizes of records, and comparisons with the size of an array with `Component_Size`; the C tests that use `'Size` | done |
| 2 | The size of class-wide objects; measure the cost | done |
| 3 | The package, made by the script; tests in `Ada2Y`; CXAI042 to CXAI045 pass | done |
| 4 | Conversions between unrelated types (question 2) | done |
| 5 | Full ACATS, the six suites, compiled code | |
| 6 | Notes | |

### Notes on step 1

* `Representation_Attribute` adds up the components. For an object of a type with variants, `Presence_Test` says which components exist; for
  a constrained subtype, its hidden constant `T@Constraint` gives the discriminants. An unconstrained type counts all variants. For a type,
  an array whose bounds depend on a discriminant still counts as one word, so `T'Size` can be less than the size of an object.
* A static size becomes a literal, so it is a universal integer, also with a `Component_Size` or `Size` clause.
* The size of a function result, `P.all` or a conversion was always 64. Now the prefix is resolved first if its subtype is not declared. The prefix
  is evaluated once, unless the size is static; then it is not evaluated.
* Two older errors were found and corrected: the test for a variant component was not resolved for a derived type (also for `X'Image`),
  and `(others => ...)` was not permitted as the default of a constrained component of a variant.
* ACATS 4.2: C34005S and C87B26B pass now. CDB3A01 is compiled now, but fails, because storage pools are not used.

### Notes on step 2

* `Declare_Class_Image` in the parser now also makes `@Class_Size (Arg : T) return Univ_Integer` for each tagged type; `Class_Size` in the
  semantic phase makes the dispatching call. It names the operation in the module of the type (`T::"@Class_Size"`), because for a type declared within a
  subprogram the simple name denoted the function itself, which does not dispatch.
* Both operations are made for each tagged type, whether they are used or not. A program that uses holders takes about 1% more time.
* Two older gaps were found, and are only recorded in `ada_2022_gaps.md`: in a positional aggregate of an extension with new discriminants,
  the inherited components come first, though the discriminants should; and the dependent expressions of a conditional expression
  cannot be of different specific types where a class-wide type is expected.

### Notes on step 3

* CXAI043 found an older gap: a use clause within a unit counts for the whole unit. So in the second of two blocks,
  with `use P;` and `use Q;`, the type name `T` denotes `P.T`. This is recorded in `ada_2022_gaps.md`; the test now uses expanded names.
* With GNAT 16.2, `Reference` raises `Program_Error`, so `bounded_holders.adb` in `Ada2Y` ends early there. See issue 5 in ACATS_2Y.

### Notes on step 4

* None of the rules of 4.6 was checked, except for private and access types: `Integer (Red)`, `Color (F)`, or `Rec1 (R2)` for two
  record types were accepted. `Is_Convertible` in the static semantics has the rules now: numeric types; arrays (number of dimensions,
  component type, enumeration index types); tagged types (upward, or downward from a class-wide operand, or
  between classes if one is of an interface); all other types need a common ancestor.
* Enumeration types with the same literals are instances with the same parameters in the engine, so
  they look related; `Enumeration_Root` compares their declarations.
* The front end's own conversions use direct names or `Sees_Full_View`, and are not checked.
* New topic `conversion_errors` in `Ada2Y`; the reported lines are the same as with GNAT 16.2. ACATS 4.2 gains B33201D, B44004E, B460004,
  B46003A and B46004A to B46004D.

## 6. Questions for the user

The user approved the plan on 2026-12-31 without changes, so the recommendations are followed.

1. **The maximum** is compared with our own sizes, which are often larger than GNAT's (section 3). The alternative is to count
   sizes as if components were packed as by GNAT, but then `X'Size` would not be the size of X, contrary to 13.3 (40).
   *Recommended:* our own sizes.
2. **Conversions between unrelated composite types**: the check is not part of this feature, but it is missing for all programs. It could
   be a step of its own here (before 4), or a new item in `ada_2022_gaps.md`. *Recommended:* a step here; the rules for tagged types and records are few.
3. **Preelaborated units**: *recommended:* not here, but a new item, since it is a whole set of rules.
