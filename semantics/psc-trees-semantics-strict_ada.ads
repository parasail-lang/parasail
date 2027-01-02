------------------------------------------------------------------------------
--                              P A R A S A I L                             --
--                                                                          --
--                     Copyright (C) 2012-2026, AdaCore                     --
--                                                                          --
-- This is free software;  you can redistribute it  and/or modify it  under --
-- terms of the  GNU General Public License as published  by the Free Soft- --
-- ware  Foundation;  either version 3,  or (at your option) any later ver- --
-- sion.  This software is distributed in the hope  that it will be useful, --
-- but WITHOUT ANY WARRANTY;  without even the implied warranty of MERCHAN- --
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public --
-- License for  more details.  You should have  received  a copy of the GNU --
-- General  Public  License  distributed  with  this  software;   see  file --
-- COPYING3.  If not, go to http://www.gnu.org/licenses for a complete copy --
-- of the license.                                                          --
--                                                                          --
-- The ParaSail language and implementation were originally developed by    --

with Ada.Containers.Vectors;
with PSC.Source_Positions;
with PSC.Symbols;
with PSC.Trees.Lists;
with PSC.Trees.Case_Construct;
with PSC.Trees.For_Loop_Construct;
with PSC.Trees.Type_Decl;
with PSC.Trees.Invocation;
with PSC.Trees.Operation;
with PSC.Trees.Property;
with PSC.Trees.Selection;

package PSC.Trees.Semantics.Strict_Ada is
   --  Support for subtypes that know their bounds, in strict Ada.
   --
   --  The strict parser (ada_strict.y) declares hidden entities next to each
   --  type or subtype T.  Their names contain an '@', so no user name can
   --  match them.  N is the number of a dimension.
   --
   --    T@First, T@Last      Bounds of a scalar subtype with a range
   --    T@Base               The unconstrained subtype, T'Base.  It is declared
   --                         for a type only.  Symbols.Lookup_In_Region
   --                         finds it for other subtypes as well.
   --    T@First_N, T@Last_N  Bounds of a constrained array subtype
   --    T@Index_1, T@Comp    Index and component subtypes of an array type
   --    T@Row                Type of the rows of a multidimensional array
   --    T@Init               Function giving the default value of a record.
   --                         Its parameters are the discriminants.
   --
   --    T@Constrain (D1, D2, ...)
   --                         Object of record type T with only the
   --                         discriminants set
   --    T@Init_From (C)      T@Init with the discriminants of C
   --    T@Matches (C, V)     Whether C and V have the same discriminants
   --    T@Checked (C, V)     V, or Constraint_Error if they do not
   --    T@Constraint         Constant with the discriminants that the
   --                         constrained subtype T requires.  If T is an
   --                         array subtype, it has the bounds.
   --
   --    X@size, X@alignment, X@component_size, X@storage_size,
   --    X@stream_size, X@machine_radix, X@external_tag
   --                         Value given by an attribute definition clause
   --                         for the type or object X
   --    T@Present (D1, ..., I, C)
   --                         Whether component I of a record with variants is
   --                         there, given the discriminants
   --    T@stream_read, T@stream_write, T@stream_input, T@stream_output,
   --    T@class_stream_read, ...
   --                         Subprogram that calls the one given by the user
   --                         for the attribute.  A record type also has operations with the
   --                         names @stream_read, and so on, which the
   --                         interpreter finds in its module.
   --    T@Put_Image (Buffer, Arg)
   --                         Calls the procedure that the user has specified
   --    T@Image_Text (Arg)   What this procedure writes, as a Univ_String
   --    T@c@position, T@c@first_bit, T@c@last_bit
   --                         Value given by a component clause for C
   --
   --    T@Constant_Indexing, T@Variable_Indexing, T@Default_Iterator,
   --    T@Implicit_Dereference
   --                         String constant with the name given for the aspect
   --    T@Integer_Literal, T@Real_Literal, T@String_Literal
   --                         The same for these aspects
   --    T@Iterator_Element   Subtype given for the aspect
   --
   --    T@Plain, T@Satisfies (V), T@Required (V), T@Enforced (V),
   --    T@Static_Predicate
   --                         For the predicates given for T itself.  See
   --                         Declare_Predicates in ada_strict.y.
   --
   --  The hidden entities of tasks and protected units are described in
   --  ada_strict.y, at Declare_Concurrent.
   --
   --  A subtype without a constraint of its own has none of these, so they
   --  are found by following the definition of the subtype.
   --
   --  This package only looks up symbols and builds trees.  The trees have
   --  no semantic information yet.

   subtype Position is Source_Positions.Source_Position;

   function Name_Symbol (Name : Optional_Tree; From : Symbols.Region_Ptr)
     return Symbols.Sym_Ptr;
   --  Return the symbol that Name denotes in region From, preferring a type.
   --  Return null if not found, or if Name selects from an object.

   function Type_Symbol (Name : Optional_Tree; From : Symbols.Region_Ptr)
     return Symbols.Sym_Ptr;
   --  Return the symbol of the type or subtype that Name denotes in region
   --  From, or null if it does not denote one.  Name need not have been
   --  through the second pass.  In fact it is better not to visit it first,
   --  since a type name used as an operand stands for a set of values.

   function Parent (Sym : Symbols.Sym_Ptr) return Symbols.Sym_Ptr;
   --  Return the subtype or type that the declaration of Sym names, for a
   --  subtype or a derived type that is not an extension, else null

   function Hidden (Sym : Symbols.Sym_Ptr; Suffix : String)
     return Symbols.Sym_Ptr;
   --  Return the entity T@Suffix that the parser has declared together with
   --  type T, which Sym is, or null

   function Have_Same_Type (Left, Right : Symbols.Sym_Ptr) return Boolean;
   --  Return True for two subtypes of the same type

   function Declared_Type (Sym : Symbols.Sym_Ptr) return Symbols.Sym_Ptr;
   --  If Sym is a subtype of strict Ada, then return the symbol of its type,
   --  else return Sym

   function Base_Subtype (Sym : Symbols.Sym_Ptr) return Symbols.Sym_Ptr;
   --  Return the symbol of the unconstrained subtype of the type of subtype
   --  Sym, which is what Sym'Base denotes

   function Is_Base_Subtype (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True for a symbol declared for T'Base, namely T@Base

   function Object_Type_Symbol (Name : Optional_Tree) return Symbols.Sym_Ptr;
   --  Return the symbol of the declared subtype of the object denoted by
   --  Name, or null if there is none.  Name has been through the second pass.

   function Checked_Call
     (Prefix : Optional_Tree; Operands : Lists.List; Its_Type : Symbols.Sym_Ptr;
      From : Symbols.Region_Ptr; Pos : Position) return Optional_Tree;
   --  For a call through Prefix, which has access-to-subprogram type Its_Type,
   --  return a call of the subprogram that has the contracts of this type, or
   --  null if it has none.  See Declare_Checked_Call in ada_strict.y.

   function Value_Subtype (Name : Optional_Tree; From : Symbols.Region_Ptr)
     return Symbols.Sym_Ptr;
   --  Like Subtype_Of, but Name can also be a conversion or a call of a
   --  function, or start with one.  Return null if it is not known, or if
   --  overloaded functions make it ambiguous.

   function Protected_Access
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Optional_Tree;
   --  If Name denotes a subprogram of a protected object, then return a
   --  lambda expression that calls it, for the attribute Access, else null.
   --  Report an error if that is not possible.

   function Result_Subtype (Func : Symbols.Sym_Ptr) return Symbols.Sym_Ptr;
   --  Return the subtype of the result of function Func, or null

   function Has_Checked_Call (Its_Type : Symbols.Sym_Ptr) return Boolean;
   --  Whether Its_Type is an access-to-subprogram type with Pre or Post

   function Not_Null_Value
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Optional_Tree;
   --  Return an expression for the value of Name, which is of an
   --  access-to-subprogram type, that raises Constraint_Error if it is null

   function Subtype_Of (Name : Optional_Tree; From : Symbols.Region_Ptr)
     return Symbols.Sym_Ptr;
   --  Return the symbol of the declared subtype of the object denoted by
   --  Name, which may be a component, or null if it is not known.  Name
   --  need not have been through the second pass.

   function User_Literal
     (Operand : Optional_Tree; Object, Sym : Symbols.Sym_Ptr)
      return Optional_Tree;
   --  If Operand is a literal, or a name of the named number Object, and type
   --  Sym has the aspect Integer_Literal, Real_Literal or String_Literal for
   --  this kind of literal, then return the equivalent call (4.2.1), which is
   --  to be resolved where Sym is declared.  Otherwise return null.  Object
   --  may be null.

   procedure Check_Literal_Aspect
     (Hidden_Name : String; From : Symbols.Region_Ptr; Pos : Position);
   --  If Hidden_Name is that of the hidden constant for one of these aspects,
   --  then check that the type may have it, and that there is a function with
   --  the right profile

   procedure Check_Put_Image_Aspect
     (Hidden_Name : String; From : Symbols.Region_Ptr; Pos : Position);
   --  If Hidden_Name is T@Put_Image_Name, then check that there is a suitable
   --  procedure

   procedure Check_Aggregate_Aspect
     (Hidden_Name : String; From : Symbols.Region_Ptr; Pos : Position);
   --  The same for the operations in the aspect Aggregate, RM 4.3.5 (6-11)

   function Checked
     (Value : Optional_Tree; Sym : Symbols.Sym_Ptr;
      From : Symbols.Region_Ptr) return Optional_Tree;
   --  Return an expression that evaluates Value, and raises Constraint_Error
   --  if it does not satisfy the constraint of subtype Sym, or
   --  Assertion_Error if it does not satisfy the predicates.  Return just
   --  Value if there is nothing to check.  Sym may be null.

   function Enforced
     (Value : Optional_Tree; Sym : Symbols.Sym_Ptr;
      From : Symbols.Region_Ptr) return Optional_Tree;
   --  Return Value with a check of the predicates of Sym

   function Default_Object
     (Value : Optional_Tree; Sym : Symbols.Sym_Ptr;
      From : Symbols.Region_Ptr) return Optional_Tree;
   --  Value is that of an object of subtype Sym without an explicit
   --  initialization.  Return it with a check of the predicates, if some part
   --  has a default value, RM 3.2.4 (31/5).  Value may be null.

   type Static_Integer is new Long_Long_Long_Integer;
   --  The value or the position number of a static expression

   type Value_Range is record
      Low, High : Static_Integer;
   end record;

   package Value_Ranges is new Ada.Containers.Vectors (Positive, Value_Range);
   subtype Value_Set is Value_Ranges.Vector;
   --  Ranges in ascending order, which are not empty and do not touch

   type Static_Subtype is record
      Is_Known : Boolean := False;
      Values   : Value_Set;
   end record;

   function Static_Values (Sym : Symbols.Sym_Ptr) return Static_Subtype;
   --  Return the values of a discrete subtype that satisfy its constraint
   --  and its predicates.  Is_Known is False if that is not static, or not
   --  understood.

   function Folded
     (OT : Optional_Tree; From : Symbols.Region_Ptr; Is_Number : Boolean)
      return Optional_Tree;
   --  If OT is a static expression of type universal_real, or a test of such
   --  values, then return a literal for its value, which was computed exactly
   --  (RM 4.9 (33)), else a null tree.  Complain about a division by zero,
   --  and about a value that is too large, unless Is_Number is True, for the
   --  expression of a number declaration.

   function Is_Large_Number
     (OT : Optional_Tree; From : Symbols.Region_Ptr) return Boolean;
   --  Return True if OT is a static expression of type universal_real whose
   --  value is too large for a floating point number

   function Rounded
     (Operand : Optional_Tree; Target : Symbols.Sym_Ptr;
      From : Symbols.Region_Ptr) return Optional_Tree;
   --  If Operand, which is converted to type Target, is static and real, and
   --  Target is an integer type, then return its exact value rounded to an
   --  integer, else Operand

   procedure Get_Truth
     (OT : Optional_Tree; From : Symbols.Region_Ptr;
      Value, Known : out Boolean);
   --  Set Known if OT is a static Boolean expression.  Value is its value.

   procedure Get_Position
     (OT : Optional_Tree; Its_Type : Symbols.Sym_Ptr;
      From : Symbols.Region_Ptr;
      Value : out Static_Integer; Known : out Boolean);
   --  Set Known if OT is a static expression of a discrete type.  Value is
   --  its position number.  Its_Type is the expected type, or null.

   function Literals_Of (Sym : Symbols.Sym_Ptr) return Lists.List;
   --  Return the literals of an enumeration type declared in strict Ada,
   --  each with a "#" in front, or an empty list for other types

   function Static_Attribute
     (T : Property.Tree; From : Symbols.Region_Ptr) return Optional_Tree;
   --  Return the value of a static Boolean attribute, P'Nonblocking, or a
   --  null tree if T is something else

   function Inherited_Literal
     (T : Selection.Tree; From : Symbols.Region_Ptr) return Optional_Tree;
   --  If T is P.L, where P is a package that does not declare L, and the
   --  derived enumeration type D in P has the literal L, then return
   --  P.D'Val (<position of L>), else a null tree

   function Static_Literal
     (Position : Static_Integer; Sym : Symbols.Sym_Ptr;
      From : Symbols.Region_Ptr; Pos : Source_Positions.Source_Position)
      return Optional_Tree;
   --  Return an expression for the value of subtype Sym with this position

   function Has_Variable_Bounds
     (Sym : Symbols.Sym_Ptr; Depth : Natural := 0) return Boolean;
   --  Return True if a bound of subtype Sym certainly depends on a variable,
   --  so that the subtype is not static

   function Depends_On_Variable
     (OT : Optional_Tree; From : Symbols.Region_Ptr; Depth : Natural := 0)
      return Boolean;
   --  Return True if the value of OT certainly depends on a variable or
   --  parameter, so that it is not static

   procedure Expand_Local_Numbers
     (Def : Optional_Tree; From : Symbols.Region_Ptr);
   --  If Def is a numeric type like Floats (N).Float, where N is a named
   --  number that is declared in a subprogram or block and not by a literal,
   --  then replace N by its value, since such a number is a local object,
   --  while type descriptors are made before the program runs.  Do the same
   --  for calls of static functions, conditional expressions and so on.

   procedure Check_Fixed_Point
     (T : Type_Decl.Tree; From : Symbols.Region_Ptr);
   --  If T declares a fixed point type, check the rules for its delta and its
   --  small, RM 3.5.9 (8), 3.5.10 (2)

   function Is_Fixed_Point (OT : Optional_Tree) return Boolean;
   --  Return True if OT is the declaration or definition of a fixed point
   --  type, or an instance of the package from which these types come

   function Is_Variable_Fixed_Point
     (OT : Optional_Tree; From : Symbols.Region_Ptr) return Boolean;
   --  Return True if OT is the declaration or definition of a fixed point
   --  type whose delta or small depends on a variable

   procedure Check_Predicate
     (Func : Operation.Tree; Region : Symbols.Region_Ptr);
   --  If Func is the hidden function T@Satisfies, check the rules for the
   --  predicate, RM 3.2.4 (15-24).  Region is that of the parameters.

   procedure Check_Loop_Subtype
     (T : For_Loop_Construct.Tree; From : Symbols.Region_Ptr);
   --  Complain about a loop over a subtype with a dynamic predicate

   procedure Check_Choices
     (T : Case_Construct.Tree; From : Symbols.Region_Ptr);
   --  Check the choices of a case, RM 5.4 (5-10)

   procedure Expand_Case
     (T : in out Case_Construct.Tree; From : Symbols.Region_Ptr);
   --  Raise Constraint_Error if the subtype of the selector has a predicate,
   --  its value does not satisfy it, and there is no choice "others",
   --  RM 5.4 (13)

   procedure Expand_Choice
     (Choice : in out Optional_Tree; From : Symbols.Region_Ptr);
   --  Choice is that of a "case".  Replace the names of subtypes that have a
   --  static predicate by ranges.

   function Validity
     (Name : Optional_Tree; From : Symbols.Region_Ptr; Pos : Position)
      return Optional_Tree;
   --  Return an expression for Name'Valid: whether the object has a value,
   --  which satisfies the constraint and the predicates of its subtype

   function Have_Same_Bounds
     (Left, Right : Symbols.Sym_Ptr; From : Symbols.Region_Ptr)
      return Boolean;
   --  Return True if the two scalar subtypes are known to have the same
   --  constraint, or none

   function Needs_Param_Check
     (Name : Optional_Tree; From : Symbols.Region_Ptr; Pos : Position)
      return Boolean;
   --  Return True if there is something for Param_Check to check

   function Param_Check
     (Name : Optional_Tree; From : Symbols.Region_Ptr; Pos : Position)
      return Optional_Tree;
   --  Return a Boolean expression that raises an exception if the parameter
   --  with the given name does not satisfy the constraint and the predicates
   --  of its subtype

   function Has_Predicate
     (Sym : Symbols.Sym_Ptr; For_Check : Boolean := False) return Boolean;
   --  Return True if a predicate applies to the subtype Sym, which may be
   --  null

   function Is_In_Predicate (Region : Symbols.Region_Ptr) return Boolean;
   --  Return True if Region is within a hidden function for a predicate

   function Is_In_Invariant (Region : Symbols.Region_Ptr) return Boolean;
   --  Return True if Region is within a hidden function for a type invariant
   --  or a default initial condition

   function Default_Test
     (Object : Optional_Tree; Sym : Symbols.Sym_Ptr;
      From : Symbols.Region_Ptr; Pos : Position) return Optional_Tree;
   --  Return a test that raises an exception if a part of Object, which is of
   --  subtype Sym and has been initialized by default, does not satisfy its
   --  type invariant or the default initial conditions that apply.  Return
   --  null if there is nothing to test.

   function Upheld_Default
     (Value : Optional_Tree; Sym : Symbols.Sym_Ptr;
      From : Symbols.Region_Ptr) return Optional_Tree;
   --  Return an expression that yields Value, a default value of subtype Sym,
   --  after this test; for a value that isn't the initial one of an object

   function Constant_Test
     (Object : Optional_Tree; Sym, Object_Sym : Symbols.Sym_Ptr;
      Pos : Position) return Optional_Tree;
   --  The same for the full declaration of a deferred constant, Object_Sym

   function Upheld_Input
     (Value : Optional_Tree; Sym : Symbols.Sym_Ptr;
      From : Symbols.Region_Ptr) return Optional_Tree;
   --  Return an expression that yields Value, the result of Sym'Input, after
   --  a check of its invariants, or Value itself if there are none

   function Read_Test
     (Name, Object : Optional_Tree; From : Symbols.Region_Ptr;
      Pos : Position) return Optional_Tree;
   --  If Name is T'Read, then return a test of Object after the call

   function Upheld_Conversion
     (Conv, Value : Optional_Tree; From : Symbols.Region_Ptr)
      return Optional_Tree;
   --  Conv is T (X) or T'Class (X), and Value is the same or an expression
   --  that checks it.  Return an expression that yields Value after a check
   --  of the invariants, or a null tree if there is nothing to check.

   function View_Test
     (Conv : Optional_Tree; From : Symbols.Region_Ptr; Pos : Position)
      return Optional_Tree;
   --  Return the test for the conversion Conv, or null.  Conv is evaluated
   --  once more.

   function Test_After_View
     (Object : Optional_Tree; Target : Symbols.Sym_Ptr;
      Is_Inherited : Boolean; From : Symbols.Region_Ptr; Pos : Position)
      return Optional_Tree;
   --  Return the test of Object after its view as Target, an ancestor of its
   --  type, was assigned to; RM 7.3.2 (12-14).  Is_Inherited is True if
   --  Object was a parameter of an operation inherited from Target.

   procedure Mark_Views (Stmt : Optional_Tree; From : Symbols.Region_Ptr);
   --  Set Is_View for the conversions in the statement Stmt that are used as
   --  variables, or might be

   procedure Mark_View (Name : Optional_Tree; From : Symbols.Region_Ptr);
   --  Set it for Name, if it is a conversion, or a component of one

   function Depends_On_Inputs_Only (Op : Operation.Tree) return Boolean;
   --  Return True if Op has no result and no parameter that it can assign

   function At_Exit (Pos : Position) return Optional_Tree;
   --  Return True'Old, which makes sure that the condition it is added to is
   --  a postcondition.  Without this, a condition for an operation that has
   --  only inputs is taken as a precondition; it can depend on designated
   --  objects and on the state of a package.

   function Accepted_Operation
     (Op : Operation.Tree; From : Symbols.Region_Ptr) return Symbols.Sym_Ptr;
   --  If Op is the body of an accept statement, return the operation that
   --  calls the entry, else null.  Its aspects include the postcondition.

   function Boundary_Test
     (Op : Operation.Tree; Op_Region, From : Symbols.Region_Ptr)
      return Optional_Tree;
   --  Return the same for the parameters and result of Op, which is declared
   --  in Decl_Region, at its normal end, RM 7.3.2 (15/5 - 19/5)

   In_Contract : Boolean := False;
   --  True while the preconditions and postconditions given in the
   --  declaration of an operation are being analyzed

   function Can_Refer_Ahead (Region : Symbols.Region_Ptr) return Boolean;
   --  Return True if Region is within a hidden operation for an aspect that
   --  can refer to a subprogram that is declared later

   function Satisfies_Predicates
     (Value : Optional_Tree; Sym : Symbols.Sym_Ptr;
      From : Symbols.Region_Ptr; Pos : Position;
      Is_Check : Boolean := False) return Optional_Tree;
   --  Return a Boolean expression that tells whether Value satisfies all
   --  predicates of the subtype Sym, or null if there are none.  If Is_Check
   --  is True, then an exception is raised instead of returning False.

   function Find
     (Sym : Symbols.Sym_Ptr; Suffix : String) return Symbols.Sym_Ptr;
   --  Return the entity Sym@Suffix, following subtype and derived type
   --  declarations, or null

   function Is_Array (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True for a type declared by an array type definition

   function Is_Record (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True for a record or private type, or an extension

   function Is_Scalar (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True if Sym is known to be a scalar type or subtype

   function Is_Access_To_Subprogram (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True if Sym is an access-to-subprogram type or subtype

   procedure Check_Prefixed_Call
     (Object, Selector : Optional_Tree; From : Symbols.Region_Ptr);
   --  Object.Selector is a call with Object as the first parameter.  Report
   --  the use of AI22-0091-1 if the type of Object is not tagged.

   function Designated_By
     (Access_Def : Optional_Tree; From : Symbols.Region_Ptr)
      return Symbols.Sym_Ptr;
   --  Return the type that the anonymous access-to-object type Access_Def
   --  designates, or null

   function Designates_Constant
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Boolean;
   --  Return True if Name, which denotes an access value, is of an
   --  access-to-constant type

   function Package_Tree (Region : Symbols.Region_Ptr) return Optional_Tree;
   --  Return the declaration of the package with the given region, or null

   function Has_Module
     (Sym : Symbols.Sym_Ptr; Must_Be_Tagged : Boolean) return Boolean;
   --  Return True if Sym is a record or private type or an extension, or
   --  derived from one, and tagged if Must_Be_Tagged

   function Is_Tagged (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True if Sym is known to be a tagged type, or a subtype of one

   function Has_Composite_Components (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True if the components of the array type Sym are arrays, records
   --  or controlled, so a string literal can't be a value of the type

   function Enumeration_Root (Sym : Symbols.Sym_Ptr) return Symbols.Sym_Ptr;
   --  Return the enumeration type that Sym is, or from which it is derived,
   --  directly or indirectly, or null if it is not an enumeration type

   function Are_Convertible_Arrays (Left, Right : Symbols.Sym_Ptr)
     return Boolean;
   --  Return False if a conversion from array type Left to Right is not
   --  legal, RM 4.6 (24.2 to 24.5): the number of dimensions or the
   --  component types differ, or an index type of one is an enumeration type
   --  that the other does not have.

   function Row_Type
     (Sym : Symbols.Sym_Ptr; Dimension : Positive) return Symbols.Sym_Ptr;
   --  Return the array type whose index is that of the given dimension

   function Index_Subtype
     (Sym : Symbols.Sym_Ptr; Dimension : Positive) return Symbols.Sym_Ptr is
     (Find (Row_Type (Sym, Dimension), "Index_1"));
   --  Return the index subtype of the given dimension of array type Sym

   function Index_Range
     (Sym : Symbols.Sym_Ptr; Dimension : Positive) return Static_Subtype;
   --  Return the index range of the given dimension of the constrained array
   --  subtype Sym.  Is_Known is False if it is not static.

   function Have_Same_Index_Ranges
     (Left, Right : Symbols.Sym_Ptr) return Boolean;
   --  Return False if the static bounds of two constrained array subtypes
   --  with the same number of dimensions differ

   function Excludes_Null (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True if Sym is an access subtype that excludes null (RM 3.10)

   function Checked_For_Mark
     (Value, Mark : Optional_Tree; From : Symbols.Region_Ptr)
      return Optional_Tree;
   --  Return Value with a check if Mark is an anonymous access type that
   --  excludes null, and otherwise just Value

   function Checked_For_Object
     (Value, Object : Optional_Tree; From : Symbols.Region_Ptr)
      return Optional_Tree;
   --  Do the same for the type of the variable Object, to which Value is
   --  assigned

   function Compare_Operations
     (Left, Right, Type_Name : Optional_Tree; Pos : Position)
      return Optional_Tree;
   --  Return a call that compares two values of the access-to-subprogram type
   --  Type_Name and returns an Ordering

   function Unresolved_Copy (OT : Optional_Tree) return Optional_Tree;
   --  Return a copy of the expression OT that can be visited again

   Quantified_Result : constant String := "Q@1";
   --  The variable for the result of a quantified expression that is turned
   --  into a loop

   function Reference_To
     (Sym : Symbols.Sym_Ptr; From : Symbols.Region_Ptr; Pos : Position)
      return Optional_Tree;
   --  Return a name for Sym that can be used in region From

   function Bound
     (Sym : Symbols.Sym_Ptr; Attribute : String; Dimension : Natural;
      From : Symbols.Region_Ptr; Pos : Position) return Optional_Tree;
   --  Return an expression for T'First or T'Last, where Attribute is "First"
   --  or "Last".  Dimension is 0 for a scalar subtype.  Return a null tree if
   --  T is not constrained.

   function Bound_Or_Base
     (Sym : Symbols.Sym_Ptr; Attribute : String;
      From : Symbols.Region_Ptr; Pos : Position) return Optional_Tree;
   --  Like Bound for a scalar subtype, but return the attribute of the type
   --  if there is no constraint

   function Is_Box (OT : Optional_Tree) return Boolean;
   --  Return True for "<>"

   function Default_Value
     (Sym : Symbols.Sym_Ptr; From : Symbols.Region_Ptr; Pos : Position;
      Bounds_Sym : Symbols.Sym_Ptr := null; Dimension : Positive := 1;
      Constraint : Lists.List := Lists.Empty_List) return Optional_Tree;
   --  Return the value of an uninitialized object of type Sym, or a null
   --  tree if it has none.  Bounds_Sym and Dimension say where to find the
   --  bounds if Sym is the type of a row.  Constraint has the index ranges
   --  if there is an explicit index constraint.

   function Has_Discriminants (Sym : Symbols.Sym_Ptr) return Boolean;

   function Has_Dynamic_Predicate (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True if a Dynamic_Predicate applies to the subtype Sym

   function Is_Constrained (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True if record type Sym has no discriminants, or a constraint

   function Has_Default_Discriminants (Sym : Symbols.Sym_Ptr)
     return Boolean;

   function Is_Constant_Object
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Boolean;
   --  Return True if Name is the name of a constant or "in" parameter

   function Constrained_Value
     (Sym : Symbols.Sym_Ptr; Suffix : String; Constraint : Lists.List;
      From : Symbols.Region_Ptr; Pos : Position) return Optional_Tree;
   --  Return the value of Sym@Suffix with the given discriminants, where
   --  Suffix is "Init" or "Constrain".  If Sym is an array type, return an
   --  array with the bounds in Constraint.  Return a null tree if Sym cannot
   --  have a constraint.

   function Representation_Attribute
     (Prefix : Optional_Tree; Attribute : String; From : Symbols.Region_Ptr;
      Pos : Position; Object_Type : Symbols.Sym_Ptr := null)
      return Optional_Tree;
   --  Return the value of an attribute like X'Size, or a null tree if
   --  Attribute (which starts with an '@') is not one of these.  Unless there
   --  is a representation clause, this describes the words that the
   --  interpreter uses.  Object_Type is the type of an object if the caller
   --  knows it; otherwise it is only known for a name with a declared
   --  subtype.

   function Constrained_By_Prefix
     (T : Invocation.Tree; From : Symbols.Region_Ptr) return Optional_Tree;
   --  If T is Mark (Constraint)'(Value), which the parser makes for the
   --  default value of a component whose constraint depends on a
   --  discriminant, then return Value adjusted to the constraint, else a
   --  null tree

   function Checked_Against
     (Object, Value : Optional_Tree; Sym : Symbols.Sym_Ptr;
      From : Symbols.Region_Ptr;
      Is_Needed, Depends_On_Object : Boolean := False) return Optional_Tree;
   --  If the discriminants of Sym have defaults, then there is no check
   --  unless Is_Needed, or Depends_On_Object and Object'Constrained.
   --  Return Value, the source of an assignment to Object of subtype Sym,
   --  with a check that both have the same discriminants if those of Object
   --  can never change

   function In_Parentheses (OT : Optional_Tree) return Optional_Tree;
   --  Return (X, Y) for an aggregate [X, Y], which means the same for an
   --  array.  Return OT if it is something else, or has only one value.

   function Has_Iterated_Component (Operands : Lists.List) return Boolean;
   --  Return True if one of the operands of an aggregate is like
   --  "for I in S => Value"

   function Bound_Of_No_Row
     (Sym : Symbols.Sym_Ptr; Attribute : String; Dimension : Positive;
      From : Symbols.Region_Ptr; Pos : Position) return Optional_Tree;
   --  Return an expression for the attribute, "@First", "@Last" or "@Length",
   --  of the given dimension of an empty array of type Sym

   type Aggregate_Problem is record
      Text  : Strings.U_String := Strings.Null_U_String;
      Place : Position := Source_Positions.Null_Source_Position;
   end record;

   function Array_Aggregate
     (Sym : Symbols.Sym_Ptr; Operands : Lists.List;
      From : Symbols.Region_Ptr; Pos : Position;
      Problem : in out Aggregate_Problem;
      Bounds_Sym : Symbols.Sym_Ptr := null; Dimension : Positive := 1;
      Constraint : Lists.List := Lists.Empty_List;
      Is_Literal : Boolean := False)
      return Optional_Tree;
   --  Return an expression that computes an array aggregate of type Sym.
   --  Return a null tree and set Problem if a rule is violated.  Return a
   --  null tree if there is an "others" but no bounds.
   --  Is_Literal is True for the characters of a string literal.

   function Designated_Type (Sym : Symbols.Sym_Ptr) return Symbols.Sym_Ptr;
   --  Return the symbol of the designated type of access type Sym, or null

   function Static_Natural
     (OT : Optional_Tree; From : Symbols.Region_Ptr) return Natural;
   --  Return the value of OT if it is a literal or the name of a constant
   --  with a static value, and not too big.  Otherwise return zero.

   procedure Expand_Record_Aggregate
     (Sym : Symbols.Sym_Ptr; Agg : Invocation.Tree;
      From : Symbols.Region_Ptr; Pos : Source_Positions.Source_Position;
      Result : out Optional_Tree);
   --  Agg is an aggregate of record type Sym.  If it has a box, a choice list,
   --  or array aggregates that need the bounds of a component, then set Result
   --  to an equivalent aggregate, else to a null tree.

   function Range_Of_Object
     (Low, High : Optional_Tree; From : Symbols.Region_Ptr; Pos : Position)
      return Optional_Tree;
   --  If Low .. High is X'Range, and X calls a function, return a declare
   --  expression that evaluates X just once, else return a null tree.
   --  Low might be T'(X'First).

   function Membership
     (Value, Choices : Optional_Tree; From : Symbols.Region_Ptr;
      Pos : Position) return Optional_Tree;
   --  Return an expression for "Value in Choices".  Choices is one choice or
   --  several joined by "|".

   function Membership_Of_Object
     (Value, Choices : Optional_Tree; From : Symbols.Region_Ptr;
      Pos : Position; Is_Typed : Boolean := False) return Optional_Tree;
   --  If Membership evaluates Value more than once, and Value calls a
   --  function, return a declare expression that evaluates it just once.
   --  Otherwise return a null tree.  If Is_Typed is True, give the object the
   --  type of a choice, or return a null tree if that is not found.

   function Qualified
     (Type_Name, Value : Optional_Tree; Pos : Position) return Optional_Tree;
   --  Return Type_Name'(Value)

   function Call
     (Func : Optional_Tree; Operands : Lists.List; Pos : Position)
      return Optional_Tree;
   --  Return Func (Operands)

   procedure Check_Components
     (Agg : in out Invocation.Tree; Sym : Symbols.Sym_Ptr;
      From : Symbols.Region_Ptr);
   --  Add range checks to the component values of Agg, an aggregate of the
   --  record type Sym that has not been visited

   procedure Evaluate_Range_Once (Const : Symbols.Sym_Ptr);
   --  If Const is the constant T@First for the lower bound of X'Range, and X
   --  calls a function, then change its value to
   --     (declare @Prefix renames X; T@High := @Prefix'Last;
   --      begin @Prefix'First)
   --  and that of T@Last to T@High, a variable made by the parser.

   function Checked_Last
     (Value : Optional_Tree; Const, Sym : Symbols.Sym_Ptr)
      return Optional_Tree;
   --  Value is the initial value of the hidden constant Const.  If that is
   --  the last bound of a subtype of Sym or of an index of type Sym, then add
   --  a check that the bounds are in the range of Sym, unless that is known.

   function Always_In_Range
     (Value : Optional_Tree; Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True if Value is an integer literal, and Sym is a subtype with
   --  bounds that are known, and include Value.  Leaving out the check means
   --  that a constant can be used where a static value is needed.

   function Member
     (Sym : Symbols.Sym_Ptr; Name : String; From : Symbols.Region_Ptr;
      Pos : Position) return Optional_Tree;
   --  Return the name of an operation of type Sym

   function Indexed_Container
     (Name : Optional_Tree; Operands : Lists.List;
      From : Symbols.Region_Ptr; Want_Variable : Boolean; Pos : Position;
      Object : Optional_Tree := Null_Optional_Tree;
      View : Symbols.Sym_Ptr := null) return Optional_Tree;
   --  If Name denotes an object of a type with user-defined indexing (RM
   --  4.1.6), then return the call that Name (Operands) stands for, else a
   --  null tree.  Nothing has been visited.  Want_Variable is True if the
   --  result might be updated.  If Object is given, then it is the name of an
   --  object with the value of the function call Name.  If View is not null,
   --  then Object is of that type, and a view of Name.

   function Is_Inherited_Operation
     (Name : Optional_Tree; From : Symbols.Region_Ptr;
      Or_Primitive : Boolean := False) return Boolean;
   --  Return True if Name is Pkg.Op, and Op might be an operation that a
   --  derived type of package Pkg inherits, or if Or_Primitive is True, some
   --  primitive operation of a tagged type of Pkg

   function Denotes_Package
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Boolean;

   function Dereferenced_Reference
     (Name, Selector : Optional_Tree; From : Symbols.Region_Ptr;
      Without_Parameters : Boolean := False)
      return Optional_Tree;
   --  If Name is an object of a reference type (RM 4.1.5) or a call on a
   --  function that returns one, and Selector is not a component of that type,
   --  then return the element that it refers to, else a null tree.  If
   --  Without_Parameters is True, then ignore functions that can have more
   --  parameters than the prefix.

   procedure Expand_Loop
     (T : in out For_Loop_Construct.Tree; From : Symbols.Region_Ptr);
   --  If T is a loop over a container or an iterator (RM 5.5.2) then replace
   --  its body by a block with a loop that updates a cursor, and have T do
   --  that once, so that its label can still be used.  This is called before
   --  the first pass over T.  A parallel loop with a chunk specification
   --  becomes a loop over the chunks, with a loop inside.

   function Aspect_Name (Sym : Symbols.Sym_Ptr; Aspect : String)
     return String;
   --  Return the name that is the value of the aspect of type Sym or of an
   --  ancestor of it, or an empty string if there is none

   function Standard_Integer (Pos : Source_Positions.Source_Position)
     return Optional_Tree;
   --  Return the name of the predefined type

   function Is_Modular (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True for a modular type

   function Max_Chunks (Count : Optional_Tree) return Optional_Tree;
   --  Return Count as an integer, with a check that it is positive

   function Chunk_Parameters (T : For_Loop_Construct.Tree) return Lists.List;
   --  Return the declaration of the chunk parameter and the iterator, if T is
   --  a loop over chunks made by Expand_Loop.  Otherwise it is empty.

   function Concurrent_Call
     (Name : Optional_Tree; Operands : Lists.List;
      From : Symbols.Region_Ptr; Pos : Position) return Optional_Tree;
   --  If Name is Object.Operation, where Object is a task or protected
   --  object, or Object.Entry (Index), then return the call of the hidden
   --  subprogram that does Name (Operands), else a null tree.  Nothing has
   --  been visited.

   procedure Adapt_Implementation
     (Op : in out Operation.Tree; From : Symbols.Region_Ptr)
     with Pre => Op.Implementation > 0;
   --  Op was made by Declare_Implementation in ada_strict.y for an entry or
   --  protected operation of a type with progenitors, and is about to be
   --  declared in the region From.  If the entry implements inherited
   --  subprograms, then give Op the profile of one of them, except for the
   --  subtypes of the parameters.  If there are not that many, then change
   --  the name of Op so that it is not visible.

   procedure Adapt_Companion
     (Op : in out Operation.Tree; From : Symbols.Region_Ptr)
     with Pre => Op.Companion_Param > 0;
   --  Op was made by With_Companions in ada_strict.y for a subprogram with an
   --  access parameter.  Change its name so that it is not visible, unless
   --  the designated type is a tagged type declared in From.

   function Object_Or_Designated_Type
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Symbols.Sym_Ptr;
   --  Return the type of the object Name, or the type that it designates.
   --  Return null if Name is not an object.

   function Concurrent_Entity
     (Sym : Symbols.Sym_Ptr; Suffix : String; Its_Type : out Symbols.Sym_Ptr)
      return Symbols.Sym_Ptr;
   --  Return the hidden entity of the task or protected type Sym, or null.
   --  Its_Type is the ancestor of Sym that it belongs to, if it is not Sym
   --  or a subtype.

   function Inherited_Access
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Optional_Tree;
   --  If Name denotes an operation that a type extension inherits, then return
   --  a lambda expression that is the value of Name'Access, else a null tree

   function Primitive_Named
     (Name : String; Its_Type : Symbols.Sym_Ptr; Index : Positive;
      Count : Natural; Key : Optional_Tree := Null_Optional_Tree;
      Depth : Natural := 0) return Symbols.Sym_Ptr;
   --  Return an operation Name of Its_Type or of one of its ancestors that has
   --  at least Count parameters, where the one at Index, or with the name
   --  Key, is of that type.  Return null if there is none.

   function Is_Timed_Name (Name : String) return Boolean;
   --  Return True for the name of an operation that is declared by
   --  With_Timed_Calls in ada_strict.y, for a timed call or a requeue

   function Module_Of (Sym : Symbols.Sym_Ptr) return Optional_Tree;
   --  Return the declaration of the module for a type, or a null tree

   function Param_Type (Param : Optional_Tree) return Optional_Tree;
   --  Return the name of the type of a parameter

   function Is_Abstract_Type (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True for an interface or a type that is declared abstract

   function Record_Parent (Sym : Symbols.Sym_Ptr) return Symbols.Sym_Ptr;
   --  Return the parent of a tagged type, or what defines another type

   function Num_Progenitors (Sym : Symbols.Sym_Ptr) return Natural;

   function Progenitor (Sym : Symbols.Sym_Ptr; N : Positive)
     return Symbols.Sym_Ptr;
   --  Return the Nth interface after the parent type in the declaration of
   --  the type Sym, or null

   Task_Number_Name : constant String := "Task@Number";
   --  See Task_Number_Function in ada_strict.y

   function Task_Number_Call
     (Object : Optional_Tree; From : Symbols.Region_Ptr) return Optional_Tree;
   --  Return a call of Task@Number if Object is of the class of a task
   --  interface, or designates such an object, or else a null tree

   function Has_No_Number
     (Object : Optional_Tree; From : Symbols.Region_Ptr) return Boolean;
   --  Return True if the type of Object is known and is neither that of a task
   --  or protected object nor an access type for them

   function Is_Requeue_Name (Name : String) return Boolean;
   --  Return True for the name p@Requeue of such an operation for a requeue

   function Is_Companion_Name (Name : String) return Boolean;
   --  Return True for the name of such a companion

   procedure Make_Access_Call
     (Name : in out Optional_Tree; Operands : in out Lists.List;
      From : Symbols.Region_Ptr);
   --  If Name (Operands) is a call on a primitive subprogram with a
   --  controlling access parameter, then change it into a call on the
   --  companion of the subprogram, which can dispatch

   function Is_Direct_Entry_Call
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Boolean;
   --  Return True if Name is Object.Op@E@Select, made by Selected_Call in
   --  ada_strict.y for the call Object.E of a timed or conditional entry
   --  call, and there is such an operation

   procedure Resolve_Timed_Call
     (Call : in out Invocation.Tree; From : Symbols.Region_Ptr;
      Is_Renamed : out Boolean);
   --  If Call was made by Selected_Call in ada_strict.y for a timed or
   --  conditional call, and does not call an entry directly, then change it
   --  to call the hidden operation P@Timed of a limited interface (see
   --  With_Timed_Calls), if there is one for the procedure P.  Otherwise
   --  change it back.  This is for P.Proc (X), where Proc is an entry renamed
   --  as a procedure, and Is_Renamed is True then.

   procedure Resolve_Requeue
     (Call : in out Invocation.Tree; From : Symbols.Region_Ptr);
   --  If Call was made by Make_Requeue in ada_strict.y for a requeue statement
   --  with the target X.P, where X is not a task or protected object, then
   --  change it to call the hidden operation p@Requeue (see With_Timed_Calls).

   function Tag_Attribute
     (Tagged_Type : Symbols.Sym_Ptr; Object : Optional_Tree;
      From : Symbols.Region_Ptr; Pos : Source_Positions.Source_Position)
      return Optional_Tree;
   --  Return an expression for the tag of Tagged_Type, or of Object if that is
   --  not null, which is an object of its class

   function Same_Storage
     (Left, Right : Optional_Tree; From : Symbols.Region_Ptr; Pos : Position)
      return Optional_Tree;
   --  Return a Boolean expression that tells whether two objects have the same
   --  storage, for Left'Overlaps_Storage (Right) and
   --  Left'Has_Same_Storage (Right), RM 13.3 (73.1/3 .. 73.10/3).  An object
   --  and a component of it are not recognized as overlapping.

   function Address_Attribute
     (Name : Optional_Tree; From : Symbols.Region_Ptr; Pos : Position)
      return Optional_Tree;
   --  Return the value of Name'Address, as an aggregate of type
   --  System.Address

   function Extended_Type (Name : Optional_Tree; From : Symbols.Region_Ptr)
     return Symbols.Sym_Ptr;
   --  Return the type of the object denoted by Name, or null if not known

   function Crosses_New_Type
     (Sym : Symbols.Sym_Ptr; Suffix : String) return Boolean;
   --  Return True if a derived type comes between Sym and the type that
   --  declares Sym@Suffix

   function Inherited
     (Sym : Symbols.Sym_Ptr; Suffix : String) return Symbols.Sym_Ptr;
   --  Like Find, but look at the ancestors of tagged types as well

   function Operation_Of
     (Sym : Symbols.Sym_Ptr; Name : String) return Symbols.Sym_Ptr;
   --  Return a primitive operation of type Sym, or another operation with
   --  the given name declared next to the type or to an ancestor of it

   function Class_Mark (Prefix : Optional_Tree) return Optional_Tree;
   --  If Prefix is T'Class, then return T.  Otherwise return a null tree.

   function Has_User_Literals (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True if type Sym, which may be null, has the aspect
   --  Integer_Literal or Real_Literal

   function Is_Image_Attribute (Id_Str : String) return Boolean;
   --  Return True for "@Image", "@Wide_Image" and "@Wide_Wide_Image", and
   --  for "@Image_Text", which is used within an expanded image

   function Image_Text
     (Sym : Symbols.Sym_Ptr; Operand : Optional_Tree;
      From : Symbols.Region_Ptr; Pos : Position;
      Is_Access : Boolean := False; Level : Natural := 0;
      Is_Unlocked : Boolean := False) return Optional_Tree;
   --  Return an expression of type Univ_String for the image of Operand,
   --  of type Sym.  Is_Access is for an access-to-object type, whose Sym can
   --  be null.  Level makes the names in nested images unique.
   --  If Is_Unlocked, then a protected object is read without a lock.  See design/rm_4_10_image_attributes_plan.md.

   function Class_Image_Text
     (Sym : Symbols.Sym_Ptr; Operand : Optional_Tree;
      From : Symbols.Region_Ptr; Pos : Position) return Optional_Tree;
   --  Return the image, as a Univ_String, of Operand of type Sym'Class

   function Class_Size
     (Sym : Symbols.Sym_Ptr; Operand : Optional_Tree;
      From : Symbols.Region_Ptr; Pos : Position) return Optional_Tree;
   --  Return the size, as a universal integer, of Operand of type Sym'Class

   function Class_Prefix (Name : Optional_Tree) return Optional_Tree;
   --  If Name is T'Class'Attribute, then return T, else null

   function Mod_Attribute
     (Name : Optional_Tree; Operands : Lists.List;
      From : Symbols.Region_Ptr; Pos : Position;
      Is_Universal : not null access function (Value : Optional_Tree)
        return Boolean) return Optional_Tree;
   --  If Name is T'Mod, then return the value of the call of it, else null.
   --  Is_Universal tells whether an operand is of type universal_integer.

   function Put_Image_Call
     (Name : Optional_Tree; Operands : Lists.List;
      From : Symbols.Region_Ptr; Pos : Position) return Optional_Tree;
   --  If Name is T'Put_Image, then return the equivalent of a call of it,
   --  else null

   function Image_String
     (Id_Str : String; Text : Optional_Tree; Pos : Position)
      return Optional_Tree;
   --  Return the value of an image attribute whose characters are Text

   function String_Of
     (Id_Str : String; Image : Optional_Tree; Pos : Position)
      return Optional_Tree;
   --  Return Image, an image attribute, as a qualified expression

   function Is_Real (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True if Sym denotes a floating point or fixed point type

   function Has_Only_Defaults
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Boolean;
   --  Return True if Name denotes a function that has parameters, but all of
   --  them have defaults

   function Is_Parameterless_Function (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True if Sym is a function, and it and the operations with the
   --  same name in the same declarative region have no parameters

   function Until_Call
     (Date : Optional_Tree; From : Symbols.Region_Ptr; Pos : Position)
      return Optional_Tree;
   --  Return the call of the function Until_Time of the package that declares
   --  the type of Date.  It returns the duration until then.

   function Task_Identity
     (Name : Optional_Tree; From : Symbols.Region_Ptr; Pos : Position)
      return Optional_Tree;
   --  If Name denotes a task, then return the value of Name'Identity, else a
   --  null tree

   function Is_Concurrent_Body (T : Operation.Tree) return Boolean;
   --  Return True if T has been made from the body of a task or of an
   --  operation of a protected unit

   procedure Expand_Concurrent_Body
     (T : in out Operation.Tree; From : Symbols.Region_Ptr);
   --  Put declarations around the statements of T, for which
   --  Is_Concurrent_Body is True, so that the names of discriminants,
   --  components and other operations denote those of the current instance

   function Is_Interval (OT : Optional_Tree) return Boolean;

   function Has_Others (Agg : Optional_Tree) return Boolean;
   --  Return True if there is an "others" in Agg or in the aggregates that
   --  are its components

   function With_Object_Bounds
     (Sym : Symbols.Sym_Ptr; Agg, Object : Optional_Tree; Pos : Position)
      return Optional_Tree;
   --  Agg is an aggregate without a prefix, of the array type Sym.
   --  If it has an "others", perhaps inside a conditional expression, and the
   --  bounds of Sym are not known, then return T (Object'First (1) ..
   --  Object'Last (1), ...)'(Agg), else return a null tree.
   --  Return True for "L .. H"

   function Is_Class_Wide (OT : Optional_Tree) return Boolean;
   --  Return True for T'Class

   function Is_Class_Wide_Subtype (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True for "subtype S is T'Class", or a subtype of S, and for a
   --  formal type in an instance whose actual type is class-wide

   function Is_Named_Number
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Boolean;
   --  Return True if Name denotes a named number, RM 3.3.2

   function Is_Variable (Name : Optional_Tree; From : Symbols.Region_Ptr)
     return Boolean;
   --  Return True if Name, which denotes an object, can be updated

   function Is_Slice_Of_Variable
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Boolean;
   --  Return True for V (Low .. High), if V can be updated

   function Is_Declare_Expr (OT : Optional_Tree) return Boolean;
   --  Return True for a declare expression

   function Is_Aggregate (OT : Optional_Tree) return Boolean;
   --  Return True for (...) that is not just a parenthesized expression

   function Stream_Attribute
     (Name : Optional_Tree; Operands : Lists.List; From : Symbols.Region_Ptr;
      Pos : Position) return Optional_Tree;
   --  If Name is T'Read, T'Write, T'Input or T'Output, or one of these for
   --  T'Class, then return the call with these operands.  It calls the
   --  subprogram that the user specified, as is known from T@stream_read and
   --  so on, or else an operation of A2X.Core.Stream_Support.  Return a null
   --  tree if Name is something else.

   function Controlled_Copy
     (Value : Optional_Tree; Sym : Symbols.Sym_Ptr; From : Symbols.Region_Ptr;
      Pos : Position) return Optional_Tree;
   --  If objects of the type Sym have a controlled part, return a call that
   --  returns a copy of Value for which Adjust has been called, else return
   --  Value

   function Ada_Streams return Symbols.Sym_Ptr;
   --  Return the symbol of package Ada.Streams, or null if the program does
   --  not use it

   function Value_Size (Sym : Symbols.Sym_Ptr) return Natural;
   --  Return the least number of bits for the values of a discrete subtype
   --  of strict Ada, or zero if its bounds are not static

   function Stream_Bytes (Sym : Symbols.Sym_Ptr) return Integer;
   --  Return the number of bytes that a value of a scalar type takes in a
   --  stream, negative if the type is signed, or zero if that is not known

   function Is_For (Op_Sym, Its_Type : Symbols.Sym_Ptr) return Boolean;
   --  Return True if a parameter of the operation is of the given type

   procedure Visit_Overridden
     (Op_Sym : Symbols.Sym_Ptr;
      Action : not null access procedure (Old : Symbols.Sym_Ptr));
   --  Call Action for each operation of an ancestor, a parent type or an
   --  interface, that has the same name and number of parameters as the
   --  primitive operation Op_Sym

   procedure Evaluate
     (OT : Optional_Tree; From : Symbols.Region_Ptr;
      Value : out Long_Long_Integer; Known : out Boolean;
      Depth : Natural := 0);
   --  Set Known if OT is a static integer expression of a simple kind

   function Is_Concurrent_Operation
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Boolean;
   --  Return True if Name, as in Object.Op or Object.Op (Index), is an entry
   --  or a protected subprogram

   function Concurrent_Aspects
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Lists.List;
   --  Return the aspects of the entry or protected subprogram Name

   function Invariant_Instances
     (Decls : Lists.List; From : Symbols.Region_Ptr) return Lists.List;
   --  For each nonabstract type T in Decls, which are in From, and each
   --  Type_Invariant'Class of an ancestor A that applies to it, return an
   --  instance T@Class_Holds_<n> of A@Class_Invariant for T; see
   --  Declare_Invariants in ada_strict.y.  In the same way
   --  T@Default_Holds_<n> is for a Default_Initial_Condition; for an untagged
   --  type only for that of T itself.

   procedure Check_Inherited_Private
     (Decls : Lists.List; From : Symbols.Region_Ptr);
   --  Decls are the declarations of the visible part of the package with
   --  region From, after the first pass.  Report the type extensions that
   --  inherit a private operation of an ancestor to which a class-wide
   --  invariant applies, RM 7.3.2 (6.1/5), when Report_Late_Errors is called.

   function Class_Wide_Operation
     (Object, Selector : Optional_Tree; From : Symbols.Region_Ptr)
      return Optional_Tree;
   --  If Object.Selector (...) is a call of the only subprogram of this name
   --  that is declared next to an ancestor type A of Object, and its first
   --  parameter is of type A'Class, then return the expanded name of the
   --  subprogram, else a null tree

   function Old_With_Tag
     (Operand : Optional_Tree; From : Symbols.Region_Ptr; Pos : Position)
      return Optional_Tree;
   --  If Operand is the name of a parameter of a specific tagged type T, then
   --  return T (T'Class (Operand)'Old), which keeps the tag and all components
   --  of the actual parameter, else a null tree

   function Is_Completion (Op : Operation.Tree) return Boolean;
   --  Return True if Op is a body, and there is another declaration of it

   function Can_Have_Class_Contract (Op : Operation.Tree) return Boolean;
   --  Return True if Op has a body and might be a primitive operation, and is
   --  not the body of an operation that has a separate declaration

   function Is_In_Checked_Operation (Region : Symbols.Region_Ptr)
     return Boolean;
   --  Return True if Region is within an operation S@Checked

   function Checked_Operation
     (Its_Type : Symbols.Sym_Ptr; Name : Optional_Tree; Num_Args : Natural;
      From : Symbols.Region_Ptr) return Optional_Tree;
   --  If a dispatching call of Name with an operand of type Its_Type'Class has
   --  to check a class-wide precondition, then return the name of the
   --  operation to be called instead, Name@Checked, else a null tree

   procedure Check_Iterator_Views
     (Decls : Lists.List; From : Symbols.Region_Ptr);
   --  Check the aspect Iterator_View of the types in Decls, which are
   --  declared in region From

   procedure Check_Class_Contracts
     (Decls : Lists.List; From : Symbols.Region_Ptr);
   --  Check the rules for Pre'Class and Post'Class of the operations and types
   --  declared by Decls in the specification of a package, RM 6.1.1 (7 .. 17)

   function Class_Contract
     (Op : Operation.Tree; Op_Region : Symbols.Region_Ptr;
      Is_Post : Boolean) return Optional_Tree;
   --  Return the class-wide precondition or postcondition of Op, from the aspects Pre'Class or Post'Class of Op and of
   --  the operations it overrides.  See "Class-wide preconditions" in
   --  design/rm_6_1_1_class_wide_contracts_plan.md.

   procedure Add_Late_Error (Place : Optional_Tree; Message : String);
   --  Report the message for Place when Report_Late_Errors is called, so that
   --  an error found in the first pass does not keep the second pass from
   --  finding others

   procedure Report_Late_Errors;
   --  Report the errors found by Check_Inherited_Private

   function Inherited_Interface_Operations
     (Decls : Lists.List; From : Symbols.Region_Ptr; Types : out Lists.List)
      return Lists.List;
   --  Return declarations for the null procedures that types in Decls inherit
   --  from their progenitors (RM 3.9.2, 3.9.4), and for the abstract
   --  subprograms that abstract types inherit.  Decls are the declarations
   --  of a package, whose region is From.  Subprograms that are overridden,
   --  or inherited from the parent type, are left out.  Types gets the
   --  declaration of the type for each one.  They must be inserted after it
   --  (see below), since a descendant that is declared later in the package
   --  must have the same operations at the same place in its descriptor.

   procedure Insert_After
     (Types, New_Decls : Lists.List; Decls : in out Lists.List);
   procedure Insert_After
     (Types, New_Decls : Lists.List; Sequence : in out Optional_Tree);
   --  Insert each of New_Decls after the corresponding element of Types,
   --  which is an element of Decls, or a part of Sequence

   function Presence_Check
     (Comp : Symbols.Sym_Ptr; Object_Name : String;
      From : Symbols.Region_Ptr; Pos : Position) return Optional_Tree;
   --  Return an expression for use in From that raises Constraint_Error if
   --  the object with this name does not have component Comp.  Return a null
   --  tree if Comp does not belong to a variant.

   procedure Expand_Delta_Aggregate
     (Sym : Symbols.Sym_Ptr; Is_Class_Wide, Is_Bracketed : Boolean;
      Base : Optional_Tree; Items : Lists.List;
      From : Symbols.Region_Ptr; Pos : Position;
      Result : out Optional_Tree;
      Problem : out Strings.U_String; Place : out Position);
   --  Set Result to a declare expression that has the value of the delta
   --  aggregate (Base with delta Items) of type Sym or Sym'Class.  It makes a
   --  copy of Base and then updates it.  If this is not possible, then set
   --  Result to a null tree and set Problem and Place.
   --  See design/rm_4_3_4_delta_aggregates_plan.md.

   function Has_Aggregate_Aspect (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True if the aspect Aggregate is specified for type Sym, or
   --  inherited

   procedure Expand_Container_Aggregate
     (Sym : Symbols.Sym_Ptr; Is_Class_Wide : Boolean; Items : Lists.List;
      From : Symbols.Region_Ptr; Pos : Position;
      Result : out Optional_Tree;
      Problem : out Strings.U_String; Place : out Position);
   --  Set Result to a declare expression that has the value of the container
   --  aggregate [Items] of type Sym or Sym'Class, which has the aspect
   --  Aggregate.  It calls Empty or New_Indexed, and then Add_Unnamed,
   --  Add_Named or Assign_Indexed for each element.  If this is not possible,
   --  then set Result to a null tree and set Problem and Place.
   --  See design/rm_4_3_5_container_aggregates_plan.md.

   procedure Expand_Reduction
     (Sym : Symbols.Sym_Ptr; Is_Class_Wide : Boolean; Attribute : Optional_Tree;
      From : Symbols.Region_Ptr; Pos : Position;
      Result : out Optional_Tree;
      Problem : out Strings.U_String; Place : out Position);
   --  Set Result to a declare expression that has the value of the reduction
   --  expression Attribute, which is a call of X'Reduce, if the type of the
   --  accumulator is Sym or Sym'Class.  If this is not possible, then set
   --  Result to a null tree and set Problem and Place.
   --  See design/rm_4_5_10_reductions_plan.md.

   type Symbol_Array is array (Positive range <>) of Symbols.Sym_Ptr;

   function Reduction_Problem
     (Attribute : Optional_Tree; From : Symbols.Region_Ptr) return String;
   --  Return a message if X'Reduce (R, I) breaks a rule that does not depend
   --  on the type of the accumulator, else an empty string

   function Reduction_Types
     (Attribute : Optional_Tree; From : Symbols.Region_Ptr)
      return Symbol_Array;
   --  Return the types that the accumulator of the reduction expression
   --  probably has, for when the context does not tell

   function Symbol_Type (Sym : Symbols.Sym_Ptr) return Symbols.Sym_Ptr;
   --  Return the symbol of the declared subtype of the object Sym

   function Component (Rec : Symbols.Sym_Ptr; Name : Optional_Tree)
     return Symbols.Sym_Ptr;
   --  Return the symbol of the component of record type Rec

end PSC.Trees.Semantics.Strict_Ada;
