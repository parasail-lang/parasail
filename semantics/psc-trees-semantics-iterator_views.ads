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

package PSC.Trees.Semantics.Iterator_Views is
   --  The aspect Iterator_View of a container type in strict Ada (RM 5.5.1
   --  (9.1/5 .. 9.6/5), 5.5.2 (12/6)).  See "Iterator_View" in
   --  design/rm_a_18_stable_containers_plan.md.  The parser declares a
   --  constant T@Iterator_View with the name given for the aspect as a string.

   function View_Type (Sym : Symbols.Sym_Ptr) return Symbols.Sym_Ptr;
   --  Return the type that is specified by the aspect for type Sym, or null
   --  if there is none.  The aspect is not inherited.

   function View_For (Name : Optional_Tree; From : Symbols.Region_Ptr)
     return Symbols.Sym_Ptr;
   --  Name is the name of a container in region From, over which a loop
   --  iterates.  Return the type of the view for the loop, or null if there
   --  is none, or if the container might be of a class-wide type.

   function Problem (Sym : Symbols.Sym_Ptr) return String;
   --  Sym is a type for which the aspect is specified.  Return a message if
   --  that is not legal, else an empty string.

end PSC.Trees.Semantics.Iterator_Views;
