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
------------------------------------------------------------------------------

with PSC.Symbols;
with PSC.Trees.Obj_Decl;
with PSC.Trees.Param_Decl;
with PSC.Trees.Semantics.Info; use PSC.Trees.Semantics.Info;
package PSC.Trees.Semantics.Unconstrained is
   --  Indefinite subtypes, and objects of strict Ada whose bounds,
   --  discriminants or tag can change (AI22-0148-3).
   --  See design/rm_3_3_unconstrained_objects_plan.md

   AI_Name : constant String := "AI22-0148-3";

   function Is_Unconstrained_Array (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True if Sym is an array subtype without bounds

   function Is_Definite (Mark : Optional_Tree; From : Symbols.Region_Ptr)
     return Boolean;
   --  Return True if the subtype Mark, seen from region From, is definite,
   --  RM 3.3 (23/5).  An array subtype is indefinite if it is unconstrained,
   --  or if the subtype of its components is indefinite and has no implicit
   --  initial value.

   function Has_Initial_Value
     (Mark : Optional_Tree; From : Symbols.Region_Ptr;
      Is_Limited : Boolean := False) return Boolean;
   --  Return True if an object of the subtype Mark does not need an explicit
   --  initial value: if the subtype is definite, or an unconstrained array,
   --  which starts as an empty one unless it is limited

   procedure Check_Variable
     (T : in out Obj_Decl.Tree; From : Symbols.Region_Ptr;
      Is_Limited : Boolean);
   --  T declares a variable without an initial value.  Complain if it needs
   --  one, RM 3.3.1 (5/2).  Is_Limited tells whether its type is limited.

   procedure Check_Component
     (T : Obj_Decl.Tree; From : Symbols.Region_Ptr; Is_Limited : Boolean);
   --  Likewise, for a component of a record or protected type

   function Owner (T : Obj_Decl.Tree; From : Symbols.Region_Ptr)
     return Symbols.Sym_Ptr;
   --  If T declares T@Is_Constrained, then return the subtype T, else null

   procedure Check_Aspect
     (T : Obj_Decl.Tree; From : Symbols.Region_Ptr; Is_Limited : Boolean);
   --  T declares an object, a component or T@Is_Constrained.  If it has the
   --  aspect Constrained, then check the rules for it, RM 3.3 (23.1, 23.2).

   procedure Check_Parameter
     (T : Param_Decl.Tree; From : Symbols.Region_Ptr; Is_Limited : Boolean);
   --  Likewise, for the formal parameter T of a subprogram or entry,
   --  RM 6.4.1 (5.5)

   procedure Check_Formal_Object
     (T : Obj_Decl.Tree; From : Symbols.Region_Ptr);
   --  If T is a formal object of mode "in out" in an instance, then check that
   --  the aspect Constrained of the actual object fits, RM 12.4 (8.4)

   procedure Check_Call (Expr : Optional_Tree; From : Symbols.Region_Ptr);
   --  Expr has been resolved.  If it is a call, then complain if an actual
   --  parameter is known to be constrained though the aspect Constrained of
   --  the formal is False, RM 6.4.1 (5.5).

   function Entry_Test (Op_Sem : Operation_Sem_Ptr) return Optional_Tree;
   --  Return an expression, which has not been analyzed, that raises
   --  Constraint_Error if the actual for a formal parameter of Op_Sem for
   --  which Constrained is False is constrained.  Otherwise its value is
   --  True.  Return a null tree if there is no such parameter.

   procedure Check_Array_Type
     (Sym : Symbols.Sym_Ptr; From : Symbols.Region_Ptr);
   --  Note the use of an indefinite subtype for the components

   procedure Check_Allocator
     (Mark : Optional_Tree; From : Symbols.Region_Ptr;
      Is_Legal : out Boolean);
   --  Mark is the subtype of an allocator without a constraint or an initial
   --  value.  Complain if it is not definite, RM 4.8 (4).

   type Aspect_Value is (Is_True, Is_False, Of_Formal, Of_Object);

   type Object_Aspect is record
      Value  : Aspect_Value;
      Formal : Symbols.Sym_Ptr;
      --  A formal parameter, if Value is Of_Formal, otherwise null
      Is_Pinned : Boolean := False;
      --  True if Value is Is_True though the discriminants have defaults: the
      --  initial value of the object, or its default, is its constraint
   end record;

   function Constrained_Aspect
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Object_Aspect;
   --  Return the aspect Constrained of the object Name, which has not been
   --  analyzed.  Is_False means that an assignment to the object can change
   --  its bounds or discriminants.  Of_Formal means that the caller decides:
   --  the value is in the hidden parameter for Formal.  Of_Object means that
   --  the object has a mark if it is constrained: it is designated by a value
   --  of a general access type, and its discriminants have defaults.

   function Aspect_Of_Actual
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Object_Aspect;
   --  Return the aspect of the actual parameter for the formal parameter Name,
   --  which has a hidden parameter.  If the aspect is given for Name, then
   --  Constrained_Aspect does not look at the actual.

   procedure Check_Access
     (Expr : Optional_Tree; Target : Type_Sem_Ptr; From : Symbols.Region_Ptr;
      Check : out Optional_Tree);
   --  Expr has been resolved.  If it is X'Access, then check that the aspect
   --  Constrained of X is that of the objects that a value of type Target
   --  designates, RM 3.10.2 (27.1).  If this is only known at run time, then
   --  set Check to a call that raises Constraint_Error if it is not so, else
   --  to a null tree.

   procedure Check_Access_Constraint (Sym : Symbols.Sym_Ptr);
   --  If Sym is an access subtype with a constraint, then check that the
   --  designated objects are constrained, RM 3.6.1 (5)

   function Renames_Constrained
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Boolean;
   --  Return True if Name denotes the renaming of a constrained object with
   --  discriminants, or a formal object whose actual is one.  The nominal
   --  subtype in the renaming might have no constraint, RM 8.5.1 (6).

   procedure Check_Part
     (Name : Optional_Tree; From : Symbols.Region_Ptr; For_Access : Boolean;
      In_Generic_Body : Boolean;
      Is_Limited : not null access function
        (Of_Type : Type_Sem_Ptr) return Boolean);
   --  Name is renamed, or is the prefix of 'Access if For_Access.  Complain if
   --  an assignment to an object that encloses it could make it vanish,
   --  RM 8.5.1 (5/5), 3.10.2 (26/3): if it is a part that depends on a
   --  discriminant, a part of an array, or a part of a view conversion, and
   --  the object is not known to be constrained.  Is_Limited tells whether a
   --  type is limited.  In_Generic_Body is True in the body of a generic unit,
   --  not of an instance, where the worst is assumed for formal types.

   function Params_Match
     (Left : Optional_Tree; Left_From : Symbols.Region_Ptr;
      Right : Optional_Tree; Right_From : Symbols.Region_Ptr) return Boolean;
   --  Return True if the aspect Constrained is the same for the nominal
   --  subtypes of two formal parameters, RM 4.9.1 (2/5)

   procedure Check_Conformance
     (Its_Body, Spec : Optional_Tree; From, Spec_From : Symbols.Region_Ptr);
   --  Complain if this is not so for a parameter of the subprogram Its_Body,
   --  which completes Spec, RM 6.3.1 (18/3)

   function Same_Aspect (Left, Right : Symbols.Sym_Ptr) return Boolean;
   --  Likewise, for two subtypes

   function Is_Flexible (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True if the aspect Constrained is False for the subtype Sym

   function Needs_Mark (Its_Type : Type_Sem_Ptr) return Boolean;
   --  Return True if objects of the given type that are constrained need the
   --  mark when an access value designates them

   --  Each formal parameter of mode "in out" or "out" whose nominal subtype is
   --  an unconstrained composite one has a hidden parameter, a Boolean that
   --  tells whether the actual parameter is constrained.  The hidden
   --  parameters follow the others, in the same order.  Only the code
   --  generator knows of them: they are in no list of parameters.

   function Has_Hidden_Parameter
     (Op : Operation_Sem_Ptr; Input : Positive) return Boolean;
   --  Return True if the formal parameter number Input of Op, not counting
   --  the result, has a hidden one

   function Num_Hidden_Parameters
     (Op : Operation_Sem_Ptr; Before : Positive := Positive'Last)
      return Natural;
   --  Return the number of hidden parameters of Op, for those formal
   --  parameters whose number is less than Before

   function Is_Forwarded_Count
     (Op : Operation_Sem_Ptr; Input : Positive) return Boolean;
   --  Return True if the formal parameter number Input of Op is Count@.  The
   --  built-in operation Op passes its parameters from Self@ on to another
   --  subprogram, and Count@ tells how many these are.

   function Forwarded_Count (Op : Operation_Sem_Ptr) return Natural;
   --  Return the value to pass for Count@, which includes the hidden ones

   function Hidden_Position (Formal : Symbols.Sym_Ptr) return Positive;
   --  Return the position of the hidden parameter for Formal among all the
   --  parameters of the subprogram, including the result

end PSC.Trees.Semantics.Unconstrained;
