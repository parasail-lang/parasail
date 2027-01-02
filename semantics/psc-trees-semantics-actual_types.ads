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
with PSC.Trees.Operation;
with PSC.Trees.Type_Decl;
package PSC.Trees.Semantics.Actual_Types is
   --  Legality rules of strict Ada for the actual type that an instance of a
   --  generic unit gives for a formal type, and for the default of a formal
   --  type (RM 12.5)

   Default_Suffix : constant String := "@Default";
   --  When a generic unit itself is analyzed, "T@Default" is a subtype that
   --  gives the default of the formal type T.  Nothing uses it.

   function Is_Default (T : Type_Decl.Tree) return Boolean;
   --  Return True if T declares the subtype T@Default

   function Formal_Name (T : Type_Decl.Tree) return String;
   --  Return the name of the formal type for which T, which can be such a
   --  default, gives the actual type

   function What (T : Type_Decl.Tree) return String is
     ("the " & (if Is_Default (T) then "default" else "actual type") & " for "
      & Formal_Name (T));
   --  How to call it in a message

   function Is_Checked_Before (T : Type_Decl.Tree) return Boolean;
   --  Return True if T gives the actual type for a formal type, but this is
   --  its default, which was checked with the generic unit

   procedure Check_Name
     (T : Type_Decl.Tree; From : Symbols.Region_Ptr; Is_Ok : out Boolean);
   --  Check that the name in T, declared in region From, is that of a type if
   --  T gives the actual type for a formal type; and if it is a default, that
   --  the type is declared before the formal type.  Is_Ok is False if there
   --  was something to report.

   procedure Check_Match
     (T : Type_Decl.Tree; From : Symbols.Region_Ptr; Is_Limited : Boolean);
   --  Check that the type named in T, declared in region From, matches the
   --  formal type, if T gives the actual type for one.  Is_Limited is True if
   --  it is limited there.  The rules for interfaces are not checked here,
   --  see Interface_Rules.  Nothing is reported if a property of the type is
   --  not known.

   function Discriminants_Of (Sym : Symbols.Sym_Ptr) return Lists.List;
   --  Return the discriminants of a type, as parameters of the function that
   --  sets them

   function Hides_Discriminants
     (Sym : Symbols.Sym_Ptr; Place : Symbols.Region_Ptr) return Boolean;
   --  Return True if the partial view of a type, as seen from Place, has no
   --  discriminants, but its full view has them

   function Has_Unknown_Discriminants
     (Sym : Symbols.Sym_Ptr; Place : Symbols.Region_Ptr) return Boolean;
   --  Return True for "type T (<>) is private", for a formal type like that,
   --  and for one that is derived from it and has no discriminants of its
   --  own, as seen from region Place

   function Place_Of (From : Symbols.Region_Ptr) return Symbols.Region_Ptr;
   --  Return the region where the instance is that declares the actual types
   --  in region From, or From itself in the sample of a generic unit

   function Are_Subtype_Conformant
     (Left : Operation.Tree; Left_From : Symbols.Region_Ptr;
      Right : Operation.Tree; Right_From : Symbols.Region_Ptr) return Boolean;
   --  Return True unless it is certain that the profiles are not subtype
   --  conformant, RM 6.3.1 (17/3).  Each is in its region.  The calling
   --  conventions are not compared.

end PSC.Trees.Semantics.Actual_Types;
