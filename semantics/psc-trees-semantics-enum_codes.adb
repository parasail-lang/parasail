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

with Ada.Characters.Handling;
with Ada.Containers.Vectors;
with Ada.Strings.Fixed;

with PSC.Strings;
with PSC.Syntax;
with PSC.Trees.Binary;
with PSC.Trees.Case_Construct;
with PSC.Trees.Identifier;
with PSC.Trees.Invocation;
with PSC.Trees.Lists;
with PSC.Trees.Operation;
with PSC.Trees.Property;
with PSC.Trees.Reference;
with PSC.Trees.Unary;
package body PSC.Trees.Semantics.Enum_Codes is

   use PSC.Symbols;
   use type Strict_Ada.Static_Integer;

   subtype Static_Integer is Strict_Ada.Static_Integer;

   package Code_Vectors is new Ada.Containers.Vectors
     (Natural, Static_Integer);

   function Lower (Str : String) return String
     renames Ada.Characters.Handling.To_Lower;

   function Enum_Rep return String is
     ("@" & Strings.To_String (PSC.Syntax.Canonical_Spelling ("Enum_Rep")));

   function Is_Attribute (Name : String) return Boolean is
     (Lower (Name) in "@enum_rep" | "@enum_val");

   function Image_Of (Literal : Optional_Tree) return String is
   --  Return the name of an enumeration literal, which starts with a "#"
      Image : constant String := Subtree_Image (Literal);
   begin
      return Image (Image'First + 1 .. Image'Last);
   end Image_Of;

   function Codes_In (Func : Sym_Ptr) return Lists.List is
   --  Return the operands of the aggregate that belongs to T@Enum_Codes
      Aspect : constant Optional_Tree := Lists.Nth_Element
        (Operation.Tree (Tree_Ptr_Of (Func.Definition).all).Aspects, 1);
   begin
      return Invocation.Tree (Tree_Ptr_Of (Reference.Tree
        (Tree_Ptr_Of (Aspect).all).Referent).all).Operands;
   end Codes_In;

   procedure Get_Codes
     (Type_Sym : Sym_Ptr; Result : out Code_Vectors.Vector;
      Has_Clause : out Boolean; Report : Boolean := False) is
   --  Return the codes of the values of Type_Sym, if there is a clause for
   --  it or for a type from which it is derived.  Result is empty if the
   --  clause is not correct; if Report is True, then say why.
      Func : constant Sym_Ptr := Strict_Ada.Find (Type_Sym, Suffix);
      Num_Values : constant Natural :=
        Lists.Length (Strict_Ada.Literals_Of (Type_Sym));
      OK : Boolean := True;

      procedure Complain (Where : Optional_Tree; Text : String) is
      begin
         OK := False;
         if Report then
            Sem_Error (Where, Text);
         end if;
      end Complain;
   begin
      Result := Code_Vectors.Empty_Vector;
      Has_Clause := Func /= null and then Not_Null (Func.Definition)
        and then Tree_Ptr_Of (Func.Definition).all in Operation.Tree;
      if not Has_Clause then
         return;
      end if;
      declare
         Items : constant Lists.List := Codes_In (Func);
         From : constant Region_Ptr := Func.Enclosing_Region;
         Values : array (1 .. Num_Values) of Static_Integer;
         Given : array (1 .. Num_Values) of Boolean := (others => False);
         Where : array (1 .. Num_Values) of Optional_Tree;
         Position : Static_Integer;
         Known : Boolean;
      begin
         for I in 1 .. Lists.Length (Items) loop
            declare
               Item : constant Optional_Tree := Lists.Nth_Element (Items, I);
               Value : Optional_Tree := Item;
            begin
               Position := Static_Integer (I) - 1;
               Known := True;
               if Tree_Ptr_Of (Item).all in Reference.Tree then
                  Value := Reference.Tree (Tree_Ptr_Of (Item).all).Referent;
                  Strict_Ada.Get_Position
                    (Reference.Tree (Tree_Ptr_Of (Item).all).Key, Type_Sym,
                     From, Position, Known);
               end if;
               if not Known then
                  Complain (Item, "Each choice must be a single value of the "
                            & "enumeration type (RM 13.4(6))");
               elsif Position not in 0 .. Static_Integer (Num_Values) - 1 then
                  Complain (Item, "There are more codes than values of the "
                            & "enumeration type (RM 13.4(4))");
                  exit;
               else
                  declare
                     Index : constant Positive := Positive (Position + 1);
                  begin
                     if Given (Index) then
                        Complain
                          (Item, "There is already a code for "
                           & Image_Of (Lists.Nth_Element
                             (Strict_Ada.Literals_Of (Type_Sym), Index)));
                     end if;
                     Given (Index) := True;
                     Where (Index) := Item;
                     Strict_Ada.Get_Position
                       (Value, null, From, Values (Index), Known);
                     if not Known then
                        Complain (Value, "The code of an enumeration literal "
                                  & "must be a static integer expression "
                                  & "(RM 13.4(6))");
                     end if;
                  end;
               end if;
            end;
         end loop;
         if OK then
            for I in Values'Range loop
               if not Given (I) then
                  Complain
                    (Func.Definition, "There is no code for "
                     & Image_Of (Lists.Nth_Element
                       (Strict_Ada.Literals_Of (Type_Sym), I))
                     & " (RM 13.4(6))");
               elsif I > 1 and then Given (I - 1)
                 and then Values (I) <= Values (I - 1)
               then
                  Complain
                    (Where (I), "The codes must be in the order of the "
                     & "enumeration literals (RM 13.4(6))");
               end if;
            end loop;
         end if;
         if OK then
            for Value of Values loop
               Result.Append (Value);
            end loop;
         end if;
      end;
   end Get_Codes;

   procedure Check_Clause (Op_Sem : Operation_Sem_Ptr; From : Region_Ptr) is
      Sym : constant Sym_Ptr := Op_Sem.Associated_Symbol;
      Ending : constant String := "@" & Suffix;
      Name : constant String := (if Sym = null then "" else Sym_Name (Sym));
      Type_Sym : Sym_Ptr;
      Codes : Code_Vectors.Vector;
      Has_Clause : Boolean;
   begin
      if Name'Length <= Ending'Length
        or else Name (Name'Last - Ending'Length + 1 .. Name'Last) /= Ending
      then
         return;
      end if;
      Type_Sym := Strict_Ada.Type_Symbol
        (Identifier.Make (Name (Name'First .. Name'Last - Ending'Length),
                          Find_Source_Pos (Op_Sem.Definition)), From);
      if Type_Sym = null then
         Sem_Error
           (Op_Sem.Definition, '"'
            & Name (Name'First .. Name'Last - Ending'Length)
            & """ is not a type");
      elsif Lists.Is_Empty (Strict_Ada.Literals_Of (Type_Sym)) then
         Sem_Error
           (Op_Sem.Definition,
            "Only the representation of an enumeration type can be specified "
            & "by an aggregate (RM 13.4(5))");
      elsif Strict_Ada.Declared_Type (Type_Sym) /= Type_Sym then
         Sem_Error
           (Op_Sem.Definition, '"' & Sym_Name (Type_Sym)
            & """ is not a first subtype (RM 13.4(5))");
      else
         Get_Codes (Type_Sym, Codes, Has_Clause, Report => True);
      end if;
   end Check_Clause;

   procedure Get_Code
     (Type_Sym : Sym_Ptr; Position : Static_Integer;
      Value : out Static_Integer; Known : out Boolean)
   is
      Codes : Code_Vectors.Vector;
      Has_Clause : Boolean;
   begin
      Value := Position;
      Known := Type_Sym /= null;
      if Known then
         Get_Codes (Type_Sym, Codes, Has_Clause);
         if Has_Clause then
            Known := Position in 0 .. Static_Integer (Codes.Length) - 1;
            if Known then
               Value := Codes (Natural (Position));
            end if;
         end if;
      end if;
   end Get_Code;

   procedure Get_Position_Of_Code
     (Type_Sym : Sym_Ptr; Code : Static_Integer;
      Value : out Static_Integer; Known : out Boolean)
   is
      Codes : Code_Vectors.Vector;
      Has_Clause : Boolean;
   begin
      Value := Code;
      Known := Type_Sym /= null;
      if Known then
         Get_Codes (Type_Sym, Codes, Has_Clause);
         if Has_Clause then
            Known := Codes.Contains (Code);
            if Known then
               Value := Static_Integer (Codes.Find_Index (Code));
            end if;
         end if;
      end if;
   end Get_Position_Of_Code;

   function Equivalent
     (Name : String; Mark, Arg : Optional_Tree; From : Region_Ptr;
      Pos : Source_Positions.Source_Position) return Optional_Tree
   is
      Is_Val : constant Boolean := Lower (Name) = "@enum_val";
      Type_Sym : constant Sym_Ptr := Strict_Ada.Type_Symbol (Mark, From);
      Codes : Code_Vectors.Vector;
      Has_Clause : Boolean;
      Alts : Lists.List;

      function Literal (Value : Static_Integer) return Optional_Tree is
         Image : constant String := Ada.Strings.Fixed.Trim
           (Static_Integer'Image (abs Value), Ada.Strings.Both);
         Result : constant Optional_Tree := Identifier.Make (Image, Pos);
      begin
         return
           (if Value >= 0 then Result
            else Unary.Make (Unary.Minus_Op, Result));
      end Literal;

      procedure Add_Alternative (Choice : Optional_Tree; Value : Static_Integer)
      is
      --  Add "when Choice => Value"
      begin
         Lists.Append (Alts, Reference.Make
           (Key => Invocation.Make
              (Invocation.Container_Aggregate,
               Prefix => Null_Optional_Tree,
               Operands => Lists.Make ((1 => Choice))),
            Referent => Literal (Value)));
      end Add_Alternative;

      function Attribute (Prefix : Optional_Tree; Name : String;
                          Operand : Optional_Tree) return Optional_Tree is
        (Invocation.Make
           (Kind => Invocation.General_Invocation,
            Prefix => Property.Make
              (Operand => Prefix, Property_Id => Identifier.Make (Name, Pos),
               Source_Pos => Pos),
            Operands => Lists.Make ((1 => Operand)),
            Source_Pos => Pos));
   begin
      if Type_Sym = null or else not Strict_Ada.Is_Scalar (Type_Sym)
        or else Strict_Ada.Is_Real (Type_Sym)
      then
         return Null_Optional_Tree;
      end if;
      Get_Codes (Type_Sym, Codes, Has_Clause);
      if Codes.Is_Empty then
         return Attribute
           (Copy_Tree (Mark), (if Is_Val then "@Val" else "@Pos"), Arg);
      end if;

      --  T'Enum_Rep (X) is
      --     Integer'Pos (case Integer'Val (T'Pos (X)) is
      --                     when 0 => <code>, ... when others => 0)
      --  T'Enum_Val (N) is
      --     T'Val (case Integer'Val (N) is
      --               when <code> => 0, ... when others => -1)
      for I in Codes.First_Index .. Codes.Last_Index loop
         if Is_Val then
            Add_Alternative (Literal (Codes (I)), Static_Integer (I));
         else
            Add_Alternative (Literal (Static_Integer (I)), Codes (I));
         end if;
      end loop;
      Add_Alternative
        (Binary.Make
           (Binary.Closed_Interval_Op, Null_Optional_Tree, Null_Optional_Tree,
            Source_Pos => Pos),
         (if Is_Val then -1 else 0));
      return Attribute
        ((if Is_Val then Copy_Tree (Mark)
          else Strict_Ada.Standard_Integer (Pos)),
         (if Is_Val then "@Val" else "@Pos"),
         Case_Construct.Make
           (Source_Pos => Pos,
            Case_Selector => Attribute
              (Strict_Ada.Standard_Integer (Pos), "@Val",
               (if Is_Val then Arg
                else Attribute (Copy_Tree (Mark), "@Pos", Arg))),
            Case_Alt_List => Alts,
            Is_Case_Expr => True));
   end Equivalent;

end PSC.Trees.Semantics.Enum_Codes;
