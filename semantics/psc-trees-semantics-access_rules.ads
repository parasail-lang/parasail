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
with PSC.Trees.Semantics.Info;
package PSC.Trees.Semantics.Access_Rules is

   --  Legality rules of strict Ada for values of access-to-subprogram types:
   --  for P'Access (RM 3.10.2 (32/5)), and for conversions, also implicit
   --  ones (RM 4.6 (24.24/6))

   use PSC.Trees.Semantics.Info;

   function Level_Of (Its_Module : Module_Sem_Ptr) return Natural;
   --  Return the number of masters, other than packages, that enclose the
   --  declaration of the composite type that Its_Module implements

   function Level_Of_First (Its_Type : Type_Sem_Ptr) return Natural;
   --  Likewise, for the type from which Its_Type is derived, directly or not,
   --  or for Its_Type itself

   procedure Note_Unrestricted_Access (Prefix : Optional_Tree);
   --  Called by the parser for the prefix of GNAT's Unrestricted_Access, which
   --  the rules do not concern

   procedure Note_Attribute (Prefix : Optional_Tree);
   --  Called by the parser for the prefix of Access or Unchecked_Access

   function Is_In_Generic_Body (From : Symbols.Region_Ptr) return Boolean;
   --  Return True if From is in the body of a generic unit, which is being
   --  analyzed itself

   procedure Check_Aliased (Prefix : Optional_Tree; From : Symbols.Region_Ptr);
   --  Complain if Prefix is that of one of these attributes and does not
   --  denote an aliased view of an object, RM 3.10.2 (9/4, 24)

   function Is_Checked_Object
     (Prefix : Optional_Tree; From : Symbols.Region_Ptr) return Boolean;
   --  Return True if Prefix is that of one of these attributes, and
   --  Check_Aliased had no complaint

   procedure Note_Access (Prefix : Optional_Tree);
   --  Prefix is the prefix of an attribute Access that denotes a subprogram,
   --  but not a protected one.  The name of a subprogram is its access value,
   --  so this is how Check_Resolved knows which names to check.

   function Is_Access (Prefix : Optional_Tree) return Boolean;
   --  Return True if Note_Access got this prefix

   procedure Note_Protected_Access
     (Value, Name : Optional_Tree; From : Symbols.Region_Ptr);
   --  Value is a lambda expression that stands for Name'Access, where Name
   --  denotes a protected subprogram

   procedure Check_Resolved
     (Expr : Optional_Tree; Target : Type_Sem_Ptr; From : Symbols.Region_Ptr);
   --  Check an expression in region From that has been resolved, and what is
   --  in it.  Target is the type that is expected, or null if not known.

end PSC.Trees.Semantics.Access_Rules;
