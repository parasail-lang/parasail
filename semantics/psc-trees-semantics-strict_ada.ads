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

with PSC.Source_Positions;
with PSC.Symbols;
with PSC.Trees.Lists;
with PSC.Trees.For_Loop_Construct;
with PSC.Trees.Invocation;

package PSC.Trees.Semantics.Strict_Ada is
   --  Support for subtypes that know their bounds, in strict Ada.
   --
   --  The strict parser (ada_strict.y) declares hidden entities next to each
   --  type or subtype T.  Their names contain an '@', so no user name can
   --  match them.  N is the number of a dimension.
   --
   --    T@First, T@Last      Bounds of a scalar subtype with a range
   --    T@First_N, T@Last_N  Bounds of a constrained array subtype
   --    T@Index_1, T@Comp    Index and component subtypes of an array type
   --    T@Row                Type of the rows of a multidimensional array
   --    T@Init               Function giving the default value of a record
   --
   --    T@Constant_Indexing, T@Variable_Indexing, T@Default_Iterator,
   --    T@Implicit_Dereference
   --                         String constant with the name given for the aspect
   --    T@Iterator_Element   Subtype given for the aspect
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

   function Declared_Type (Sym : Symbols.Sym_Ptr) return Symbols.Sym_Ptr;
   --  If Sym is a subtype of strict Ada, then return the symbol of its type,
   --  else return Sym

   function Object_Type_Symbol (Name : Optional_Tree) return Symbols.Sym_Ptr;
   --  Return the symbol of the declared subtype of the object denoted by
   --  Name, or null if there is none.  Name has been through the second pass.

   function Subtype_Of (Name : Optional_Tree; From : Symbols.Region_Ptr)
     return Symbols.Sym_Ptr;
   --  Return the symbol of the declared subtype of the object denoted by
   --  Name, which may be a component, or null if it is not known.  Name
   --  need not have been through the second pass.

   function Checked
     (Value : Optional_Tree; Sym : Symbols.Sym_Ptr;
      From : Symbols.Region_Ptr) return Optional_Tree;
   --  Return an expression that evaluates Value, and raises Constraint_Error
   --  if it is not in the range of the scalar subtype Sym.  Return just Value
   --  if there is nothing to check.  Sym may be null.

   function Param_Check
     (Name : Optional_Tree; From : Symbols.Region_Ptr; Pos : Position)
      return Optional_Tree;
   --  Return a Boolean expression that raises Constraint_Error if the
   --  parameter with the given name does not satisfy the constraint of its
   --  subtype

   function Find
     (Sym : Symbols.Sym_Ptr; Suffix : String) return Symbols.Sym_Ptr;
   --  Return the entity Sym@Suffix, following subtype and derived type
   --  declarations, or null

   function Is_Array (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True for a type declared by an array type definition

   function Row_Type
     (Sym : Symbols.Sym_Ptr; Dimension : Positive) return Symbols.Sym_Ptr;
   --  Return the array type whose index is that of the given dimension

   function Index_Subtype
     (Sym : Symbols.Sym_Ptr; Dimension : Positive) return Symbols.Sym_Ptr is
     (Find (Row_Type (Sym, Dimension), "Index_1"));
   --  Return the index subtype of the given dimension of array type Sym

   function Unresolved_Copy (OT : Optional_Tree) return Optional_Tree;
   --  Return a copy of the expression OT that can be visited again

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

   function Array_Aggregate
     (Sym : Symbols.Sym_Ptr; Operands : Lists.List;
      From : Symbols.Region_Ptr; Pos : Position;
      Bounds_Sym : Symbols.Sym_Ptr := null; Dimension : Positive := 1)
      return Optional_Tree;
   --  Return an expression that computes an array aggregate of type Sym.
   --  Return a null tree if there is an "others" but no bounds.

   function Membership
     (Value, Choices : Optional_Tree; From : Symbols.Region_Ptr;
      Pos : Position) return Optional_Tree;
   --  Return an expression for "Value in Choices".  Choices is one choice or
   --  several joined by "|".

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
      From : Symbols.Region_Ptr; Want_Variable : Boolean; Pos : Position)
      return Optional_Tree;
   --  If Name denotes an object of a type with user-defined indexing (RM
   --  4.1.6), then return the call that Name (Operands) stands for, else a
   --  null tree.  Nothing has been visited.  Want_Variable is True if the
   --  result might be updated.

   function Is_Inherited_Operation
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Boolean;
   --  Return True if Name is Pkg.Op, and Op might be an operation that a
   --  derived type of package Pkg inherits

   function Denotes_Package
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Boolean;

   function Dereferenced_Reference
     (Name, Selector : Optional_Tree; From : Symbols.Region_Ptr)
      return Optional_Tree;
   --  If Name is a call on a function that returns a reference type (RM
   --  4.1.5), and Selector is not a component of that type, then return the
   --  element that the result refers to, else a null tree

   procedure Expand_Loop
     (T : in out For_Loop_Construct.Tree; From : Symbols.Region_Ptr);
   --  If T is a loop over a container or an iterator (RM 5.5.2) then replace
   --  its body by a block with a loop that updates a cursor, and have T do
   --  that once, so that its label can still be used.  This is called before
   --  the first pass over T.

   function Is_Interval (OT : Optional_Tree) return Boolean;
   --  Return True for "L .. H"

   function Is_Aggregate (OT : Optional_Tree) return Boolean;
   --  Return True for (...) that is not just a parenthesized expression

end PSC.Trees.Semantics.Strict_Ada;
