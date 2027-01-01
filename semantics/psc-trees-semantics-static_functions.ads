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
with PSC.Trees.Semantics.Info; use PSC.Trees.Semantics.Info;
private package PSC.Trees.Semantics.Static_Functions is
--  Static expression functions in strict Ada: the aspect Static, RM 6.8

   function Find
     (Name : Optional_Tree; From : Symbols.Region_Ptr; Num_Actuals : Natural)
      return Symbols.Sym_Ptr;
   --  Return the symbol of the static expression function that Name denotes in
   --  region From.  Return null if there is none, or more than one that has
   --  at least Num_Actuals parameters.

   procedure Check_Declaration
     (Op_Sem : Operation_Sem_Ptr; From : Symbols.Region_Ptr);
   --  Check a subprogram declaration, or a body that acts as one, RM 6.8
   --  (3.6/5, 5.1/5 to 5.7/5)

   procedure Check_Number (Value : Optional_Tree; From : Symbols.Region_Ptr);
   --  Value is that of a number declaration, which must be static, RM 3.3.2
   --  (3)

   procedure Check_Completion (Op_Sem : Operation_Sem_Ptr);
   --  Check that Static is not specified for the body of a subprogram that
   --  has been declared before

end PSC.Trees.Semantics.Static_Functions;
