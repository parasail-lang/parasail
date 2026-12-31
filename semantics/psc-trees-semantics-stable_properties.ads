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

with Ada.Containers.Vectors;

with PSC.Symbols;
with PSC.Trees.Lists;
with PSC.Trees.Operation;
package PSC.Trees.Semantics.Stable_Properties is
   --  The aspects Stable_Properties and Stable_Properties'Class of strict Ada
   --  (RM 7.3.4).  See design/rm_7_3_4_stable_properties_plan.md.
   --
   --  The parser declares a function T@Stable for a type T with the aspect,
   --  and T@Stable_Class for the class-wide aspect.  These are never called.
   --  Like a subprogram with the aspect, they have it in Operation.Aspects,
   --  with one of these keys.

   Specific_Key   : constant String := "Stable_Properties";
   Class_Wide_Key : constant String := "Stable_Properties@Class";

   type Stable_Property is record
      Name : Optional_Tree;
      --  As it is written in the aspect
      Func : Symbols.Sym_Ptr;
   end record;

   package Property_Vectors is new Ada.Containers.Vectors
     (Positive, Stable_Property);

   procedure Check_Aspects
     (Op : Operation.Tree; Op_Sym : Symbols.Sym_Ptr;
      From : Symbols.Region_Ptr);
   --  Report the errors in the aspects of Op, which is declared in region
   --  From, or in those of the type that Op stands for.  Warn if Op is the
   --  body of a property function with a direct call of a subprogram whose
   --  postcondition calls that function again, because of its properties.

   procedure Check_Renaming
     (Name : Optional_Tree; Op : Operation.Tree;
      Op_Sym, Renamed : Symbols.Sym_Ptr);
   --  Report an error at Name if Op, which is a renaming of Renamed, violates
   --  RM 7.3.4 (17/5).  Only types with stable properties are considered:
   --  otherwise the rule would forbid each primitive renaming of a subprogram
   --  that isn't primitive.

   function Specific_Test
     (Op : Operation.Tree; Op_Sym : Symbols.Sym_Ptr;
      Op_Region : Symbols.Region_Ptr) return Optional_Tree;
   --  Return the expression that RM 7.3.4 (28/5) adds to the specific
   --  postcondition of Op, or a null tree

   function Class_Wide_Test (Op_Sym : Symbols.Sym_Ptr) return Optional_Tree;
   --  Return the expression that RM 7.3.4 (29/5) adds to the class-wide
   --  postcondition of an operation, which can be abstract or a null
   --  procedure, or a null tree.  Its names are those of the declaration of
   --  the operation.

   function Inherited_Operations
     (Decls, Private_Decls : Lists.List; From : Symbols.Region_Ptr;
      Types : out Lists.List) return Lists.List;
   --  Decls are the declarations in region From after the first pass, and
   --  Private_Decls those of the private part, maybe before it.  For each
   --  derived type in Decls with stable properties of its own, return a
   --  declaration for each subprogram that it inherits and does not override,
   --  which has a parameter to be checked, RM 7.3.4 (29.c/5).  It calls the
   --  inherited one.  The declaration of the type is the corresponding
   --  element of Types; see Strict_Ada.Insert_After.

end PSC.Trees.Semantics.Stable_Properties;
