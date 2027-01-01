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

with PSC.Source_Positions;
with PSC.Symbols;
with PSC.Trees.Semantics.Info; use PSC.Trees.Semantics.Info;
with PSC.Trees.Semantics.Strict_Ada;
private package PSC.Trees.Semantics.Enum_Codes is
--  Enumeration representation clauses in strict Ada, and the attributes
--  Enum_Rep and Enum_Val, RM 13.4.  Objects always hold position numbers, so
--  the codes only matter for the attributes.
--
--  The parser declares a function T@Enum_Codes for "for T use (...)", which
--  has the aspect Enum_Codes with the aggregate as its value.

   Suffix : constant String := "Enum_Codes";

   function Enum_Rep return String;
   --  Return "@Enum_Rep", as it was spelled first

   procedure Check_Clause
     (Op_Sem : Operation_Sem_Ptr; From : Symbols.Region_Ptr);
   --  If Op_Sem is such a function, then check the clause

   function Is_Attribute (Name : String) return Boolean;
   --  Return True for "@Enum_Rep" and "@Enum_Val", in any case

   procedure Get_Code
     (Type_Sym : Symbols.Sym_Ptr; Position : Strict_Ada.Static_Integer;
      Value : out Strict_Ada.Static_Integer; Known : out Boolean);
   --  Return the code of the value with this position number.  Known is False
   --  if there is none.

   procedure Get_Position_Of_Code
     (Type_Sym : Symbols.Sym_Ptr; Code : Strict_Ada.Static_Integer;
      Value : out Strict_Ada.Static_Integer; Known : out Boolean);
   --  The inverse of Get_Code

   function Equivalent
     (Name : String; Mark, Arg : Optional_Tree; From : Symbols.Region_Ptr;
      Pos : Source_Positions.Source_Position) return Optional_Tree;
   --  Return an expression with the value of Mark'Name (Arg), where Name is
   --  one of the two attributes, or a null tree if Mark is not a discrete
   --  subtype

end PSC.Trees.Semantics.Enum_Codes;
