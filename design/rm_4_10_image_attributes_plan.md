# Plan: image attributes and `Put_Image` (RM 4.10, A.4.12)

Started 2026-12-27. Objectives and tests: `ACATS_2Y/Tests_RM_4_10` (B4A0001, C4A0002 to
C4A0006) and `ACATS_2Y/Tests_RM_A_4_12` (CXA4040, CXA4041).

## 1. Situation

`'Image` works for scalar types only, as `T'Image (X)` and `X'Image`. The attribute of the
A2X type returns a `Univ_String`, which `Standard."string_image"` turns into a `String` that
follows the rules of Ada. `'Wide_Image` and `'Wide_Wide_Image` are missing for all types.
`Big_Integer` and `Big_Real` use `Image_Function`, an aspect of our own. There is no
`Put_Image`, no `Ada.Strings.Text_Buffers` and no `Ada.Strings.UTF_Encoding`.

## 2. Two ways to do it

* **As for streams:** a routine of the interpreter that walks the value, guided by its type
  descriptor. The descriptor has no names of components, and no operations of scalar and
  array types, so a `Put_Image` of such a type would not be called for a component (the same
  limit as for streams, CDD2A03).
* **In the front end:** `X'Image` is replaced by an expression that builds the image. The
  names, the variants and the aspects are known there, and it needs nothing new in compiled
  code. The expression is finite: values of access types are not followed.

The second way is chosen. Only class-wide types need something at run time (5).

## 3. The text of an image

`Image_Text (T, X)`, in `Strict_Ada`, returns an expression of type `Univ_String`, whose
characters can be any of Unicode:

| Type | Expression |
|---|---|
| With `Put_Image` | `T@Image_Text (X)`, see 4; also for an untagged type derived from it |
| Scalar | What it is now, `Attributes.Ada_Image (T.@Image (X))` |
| Access | `"NULL"` or `"(ACCESS " & hexadecimal & ")"`, by an operation of `Access_Values` |
| Array | `A."array_image" (Index_Text, Comp_Text)` in `A2X.Core.Array_Types`, with two functions that call `Image_Text` for the index and the component. A row of a matrix is a component |
| Record | `(declare R : T renames X; begin "(A => " & ... & ", B => " & ... & ")")`, with a conditional expression for each component of a variant |
| Private | That of the full type, as the RM says (27/5) |
| Task, protected | See 5 |

The attributes are then

* `X'Image`: `Standard."from_univ" (Image_Text (X))` with the type `String`, and so on for
  `Wide_String` and `Wide_Wide_String`. A character that is not in `Character` becomes `'?'`
  (this is implementation defined).
* `T'Put_Image (B, X)`: the user's procedure, or `B.Wide_Wide_Put (T'Wide_Wide_Image (X))`.

Which form is used where the RM leaves a choice: no line ends; positional notation for an array
if 43/5 permits it, but a string literal for a string all of whose characters are graphic; the
leading space of a number is kept.

## 4. Specifying `Put_Image`

The parser turns `Put_Image => P` and `for T'Put_Image use P` into a hidden function at the end
of the declarative list, like those for streams, because P can be declared later:

    function T@Image_Text (Arg : T) return Univ_String is
       Buffer : Ada.Strings.Text_Buffers.Unbounded.Buffer_Type;
    begin
       P (Buffer, Arg);
       return "to_univ" (Buffer.Wide_Wide_Get);
    end;

and a second one, `T@Put_Image (Buffer, Arg)`, that calls P. The unit that has the aspect gets
a dependence on `Ada.Strings.Text_Buffers.Unbounded`. So a component's image starts in a buffer of
its own, without indentation; this is allowed, since the default implementation never indents.

The rules (4/6, 28/5) are checked where the aspect is resolved: not an interface type; a
nonabstract procedure with the two parameters.

## 5. Tagged types, tasks and protected types

* **Extensions.** The nearest ancestor A with a `Put_Image` gives `(` text of A ` with ` new
  components `)`; without one it is the record of all components. A null extension has the image
  of its parent type.
* **Class-wide.** The name of the tag, `'`, and the image of the specific type, which only the
  object knows. The parser gives each tagged type an operation `@image_text`, whose body is the
  image of the specific type, and the type descriptor gets its index, like `Stream_Ops`. These
  operations are only copied into the module of the type if the program has an image of a
  class-wide type; measure the cost.
* **Tasks:** `(TASK <image of the id>)`, with the discriminants.
* **Protected:** `(PROTECTED with ...)` from one protected function that is made if the image is
  used, if that is possible; if not, the components are read one by one, and this is noted.

## 6. Language-defined types

`Put_Image` is specified for the containers, the big numbers (in place of `Image_Function`),
`Unbounded_String`, `Bounded_String`, `Float_Random.State` and `Discrete_Random.State`, and
`Task_Id`. If the dependence on text buffers makes programs that use containers slower to start,
`Image_Function` stays as an internal aspect for the library, since it needs no buffer.

## 7. Steps, each with a commit

1. `Ada.Strings.UTF_Encoding` with its children, and `Ada.Strings.Text_Buffers` with
   `Unbounded` and `Bounded`. (CXA4040, CXA4041)
2. `'Wide_Image` and `'Wide_Wide_Image`; images of access types. (C4A0006)
3. Default images of arrays and records. (C4A0002)
4. `Put_Image`: specified, called, composed; the rules. (C4A0003, B4A0001)
5. Class-wide types, extensions, tasks and protected types. (C4A0004)
6. Language-defined types. (C4A0005)

After each step: the `Ada2Y` suite, the ACATS_2Y tests and a random sample. Compiled code was
checked on 2026-12-28, when the finalization work was done, and gives the same results.

## 8. Progress

All six steps were done on 2026-12-27. The full ACATS shows no regression: 12 more C tests pass
or get further, and the tests B34005* to B34008B miss one more error each, since they are of
Ada 83 and `T'Image` of a composite type is legal now. `X'Tag` was wrong for an object seen as
one of an interface type, which was found by step 5 and is corrected.
