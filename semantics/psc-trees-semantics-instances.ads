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

with PSC.Symbols;
with PSC.Trees.Lists;
with PSC.Trees.Module;
with PSC.Trees.Operation;
package PSC.Trees.Semantics.Instances is
   --  Instantiation of generic units in strict Ada, by copying the trees of
   --  the generic unit.  See "Generic units" in design/ada_rts_notes.md.
   --
   --  A generic unit is recorded here in the first pass, and its tree is
   --  emptied, so that it is never analyzed itself.  A generic subprogram G
   --  is represented by a generic package G that contains a subprogram G.
   --  An instance becomes an ordinary package that starts with declarations
   --  for the formal parameters, such as "subtype T is !Integer".
   --
   --  A name in the copy is looked up from where the generic unit was
   --  declared (see Region.Lookup_Parent).  Actual parameters belong to the
   --  place of the instance, so their names are marked with a '!'.

   type Template_Index is new Natural;
   No_Template : constant Template_Index := 0;

   function Deep_Copy (OT : Optional_Tree; Mark : Boolean := False)
     return Optional_Tree;
   --  Return a copy of OT that has no semantic information.  Unlike
   --  Copy_Tree, this covers statements and declarations.  If Mark is True,
   --  put a '!' in front of each name that is directly visible.

   type Name_Changer is access function (Name : Strings.U_String)
     return Strings.U_String;

   function Renamed_Copy (OT : Optional_Tree; Rename : Name_Changer)
     return Optional_Tree;
   --  Like Deep_Copy, but replace each identifier that is directly visible,
   --  and not declared within OT, by the result of Rename

   type Name_Noter is access procedure (Name : String);

   procedure Note_Names (OT : Optional_Tree; Note : Name_Noter);
   --  Call Note with each identifier in OT, which can be a statement

   function New_Template (Spec : in out Module.Tree; Region : Symbols.Region_Ptr)
     return Template_Index;
   --  Record a generic package, and make Spec the spec of an empty package
   --  that is not generic.

   procedure Add_Body
     (Template : Template_Index; Unit : in out Module.Tree;
      Region : Symbols.Region_Ptr);
   --  Record the body of a generic package, and make Unit an empty body

   procedure Add_Body
     (Template : Template_Index; Unit : in out Operation.Tree;
      Region : Symbols.Region_Ptr);
   --  Record the body of a generic subprogram, and make Unit the body of a
   --  procedure "Name@Body" that does nothing.

   function Has_Body (Template : Template_Index) return Boolean;

   procedure Expand_Spec
     (Template : Template_Index; Unit : in out Module.Tree;
      Is_Whole_Sample : Boolean; Parent : out Symbols.Region_Ptr);
   --  Unit is an instance of the template.  Fill in its declarations.
   --  Is_Whole_Sample is True if Unit was made by Make_Sample; the sample of
   --  a formal package can have actual parameters and defaults.
   --  Parent is where names in them are to be looked up.

   procedure Expand_Body
     (Template : Template_Index; Unit : in out Module.Tree;
      Parent : out Symbols.Region_Ptr);

   function Make_Sample (Template : Template_Index; Is_Interface : Boolean)
     return Optional_Tree;
   --  Return the spec or body of an instance that is analyzed to find the
   --  errors in the generic unit, and for which no code is made.  In place of
   --  the actual parameters it has declarations of its own, for example a
   --  new record type for a formal private type.  See Sample_Of.

   function Why_Not_Shared (Template : Template_Index) return String;
   --  Return an empty string if the bodies of the instances can call a shared
   --  copy of the generic unit; otherwise return the reason why not

   function Spec_Region (Template : Template_Index) return Symbols.Region_Ptr;
   --  Return the region where the generic unit is declared

   function Body_Region (Template : Template_Index) return Symbols.Region_Ptr;
   --  Return the region in which names in the body are looked up

   function Unit_Name (Template : Template_Index) return String;
   --  Return the name with which the generic unit was declared

   function Exports (Template : Template_Index) return Lists.List;
   --  Return the visible declarations of the generic package as they were
   --  written

   function Formals (Template : Template_Index) return Lists.List;
   --  Return the formal parameters of the generic unit

   function Has_Uninitialized (Template : Template_Index) return Boolean;
   --  Return True if the body has a variable without an initial value that
   --  might be of a formal type

   function Is_Sample (Unit : Module.Tree) return Boolean;
   --  Return True if Unit is the sample instance with which a generic unit is
   --  analyzed

   function Is_Shared (Template : Template_Index) return Boolean;
   --  Return True if Make_Shared has been called for it

   function Make_Shared (Template : Template_Index; Is_Interface : Boolean)
     return Optional_Tree;
   --  Return the spec or body of a module that represents the generic unit.
   --  It keeps the formal parameters, like a generic in the other languages.

   procedure Forward_Body
     (Template : Template_Index; Unit : in out Module.Tree;
      Parent : out Symbols.Region_Ptr);
   --  Unit is the body of an instance of the template.  Fill in subprograms
   --  that call those of the shared unit.

   function As_Block_Body (Unit : Module.Tree) return Optional_Tree;
   --  Return the declarations and statements of a package that is declared
   --  within a subprogram, as a sequence of statements

   procedure Move_Statements (Unit : in out Module.Tree);
   --  Unit is the body of a package that is not within a subprogram.  Move
   --  its statements into a function, and declare a constant that calls it.

   procedure Put_Types_First (Decls : in out Lists.List);
   --  Decls are the declarations of a package within a subprogram.  The
   --  private types and deferred constants come last, since only their full
   --  declarations are kept, so move what refers to them after those.

   function Sequence (Items : Lists.List) return Optional_Tree;
   --  Return the declarations or statements separated by ";".  Any packages
   --  among them are put into block statements.

   function Is_Dereference (Name : Optional_Tree) return Boolean;
   --  Return True for F.all

   function Renaming_Of_Dereference (Decl, Renamed : Optional_Tree)
     return Lists.List;
   --  Decl is the declaration of a subprogram that renames F.all, which is
   --  given by Renamed.  Return the declarations of an access type, of a
   --  constant with the value of F, which is evaluated just once,
   --  RM 8.5.4 (8.1), and, as the last one, of a subprogram that calls it.

   function Operator_Renaming (Decl, Renamed : Optional_Tree)
     return Optional_Tree;
   --  Return the declaration Decl of a function as a renaming of Renamed.
   --  If that is a relational or logical operator, "**" or "&", return an
   --  expression function that calls it, since these are not operations in
   --  the library, or not ones that can be called without the type.

   function Copy_Unanalyzed (OT : Optional_Tree) return Optional_Tree;
   --  Return a complete copy of a tree, without semantic information

   procedure Make_Body_Of_Renaming (Decl : Optional_Tree);
   --  Turn Decl, a renaming of a subprogram, into a body that calls the
   --  subprogram.  This is needed if it completes a declaration, since there
   --  might be calls before it.

   function Is_Any_Value (Value : Optional_Tree) return Boolean;
   --  Return True if Value is what stands for the value of a formal object
   --  when a generic unit itself is analyzed

end PSC.Trees.Semantics.Instances;
