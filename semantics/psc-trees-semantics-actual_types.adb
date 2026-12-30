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
with PSC.Trees.Identifier;
with PSC.Trees.Qualifier;
with PSC.Trees.Semantics.Strict_Ada;
package body PSC.Trees.Semantics.Actual_Types is

   use Symbols;

   function Is_Default (T : Type_Decl.Tree) return Boolean is
      Name : constant String := Subtree_Image (T.Name);
   begin
      return Name'Length > Default_Suffix'Length
        and then Name (Name'Last - Default_Suffix'Length + 1 .. Name'Last) =
          Default_Suffix;
   end Is_Default;

   function Formal_Name (T : Type_Decl.Tree) return String is
      Name : constant String := Subtree_Image (T.Name);
   begin
      return
        (if Is_Default (T)
         then Name (Name'First .. Name'Last - Default_Suffix'Length)
         else Name);
   end Formal_Name;

   function Is_Checked_Before (T : Type_Decl.Tree) return Boolean is
     (Not_Null (T.Formal) and then Not_Null (T.Default)
      and then not Is_Default (T));

   function Is_Before (Left, Right : Source_Positions.Source_Position)
     return Boolean is
      use type Strings.U_String_Index, Source_Positions.Line_Number,
        Source_Positions.Column_Number;
   begin
      return Left.File = Right.File
        and then (Left.Line < Right.Line
                  or else (Left.Line = Right.Line
                           and then Left.Col < Right.Col));
   end Is_Before;

   procedure Check_Name (T : Type_Decl.Tree; From : Region_Ptr) is
      Sym : Sym_Ptr;
      Mark : Optional_Tree;
   begin
      if Is_Null (T.Formal) or else Is_Null (T.Type_Definition)
        or else Is_Checked_Before (T)
      then
         return;
      end if;
      Mark := Qualifier.Unqualified_Tree (T.Type_Definition);
      Sym := Strict_Ada.Type_Symbol (Mark, From);
      if Sym = null then
         if Strict_Ada.Denotes_Package (Mark, From) then
            Sem_Error
              (Mark, "the "
               & (if Is_Default (T) then "default" else "actual parameter")
               & " for " & Formal_Name (T) & " must be a type");
         end if;
      elsif Is_Default (T) and then Sym.Enclosing_Region = From
        and then Tree_Ptr_Of (Mark).all in Identifier.Tree
      then
         if Sym_Name (Sym) = Formal_Name (T) then
            Sem_Error
              (Mark, "the default for " & Formal_Name (T)
               & " cannot be this type itself");
         elsif Is_Before (Find_Source_Pos (Mark), Sym.Source_Pos) then
            Sem_Error
              (Mark, """" & Subtree_Image (Mark)
               & """ is not visible, since it is declared later");
         end if;
      end if;
   end Check_Name;

end PSC.Trees.Semantics.Actual_Types;
