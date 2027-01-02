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

with PSC.Source_Positions;
with PSC.Ada_Issues;
with PSC.Trees.Identifier;
with PSC.Trees.Invocation;
with PSC.Trees.Lists;
with PSC.Trees.Module;
with PSC.Trees.Obj_Decl;
with PSC.Trees.Operation;
with PSC.Trees.Param_Decl;
with PSC.Trees.Qualified_Name;
with PSC.Trees.Qualifier;
with PSC.Trees.Reference;
with PSC.Trees.Selection;
with PSC.Trees.Semantics.Actual_Types;
with PSC.Trees.Semantics.Unconstrained;
with PSC.Trees.Semantics.Globals;
with PSC.Trees.Semantics.Instances;
with PSC.Trees.Semantics.Strict_Ada;
package body PSC.Trees.Semantics.Interface_Rules is

   use Symbols;
   use Module;

   use type Operation.Indicator_Enum;

   package Sym_Vectors is new Ada.Containers.Vectors (Positive, Sym_Ptr);

   Max_Depth : constant := 50;
   --  Limit for chains of types, in case one is derived from itself

   function Module_In (Decl : Optional_Tree) return Optional_Tree is
   --  Return the module of the type that is declared by Decl, or null
      Def : Optional_Tree;
   begin
      if Is_Null (Decl) or else Tree_Ptr_Of (Decl).all not in Type_Decl.Tree
        or else Is_Null
          (Type_Decl.Tree (Tree_Ptr_Of (Decl).all).Type_Definition)
      then
         return Null_Optional_Tree;
      end if;
      Def := Qualifier.Unqualified_Tree
        (Type_Decl.Tree (Tree_Ptr_Of (Decl).all).Type_Definition);
      if Tree_Ptr_Of (Def).all not in Invocation.Tree then
         return Null_Optional_Tree;
      end if;
      Def := Invocation.Tree (Tree_Ptr_Of (Def).all).Prefix;
      return
        (if Not_Null (Def) and then Tree_Ptr_Of (Def).all in Module.Tree
         then Def else Null_Optional_Tree);
   end Module_In;

   function Formal_Module (Formal : Optional_Tree) return Optional_Tree is
   --  Return the module of a formal type of a generic unit, or null.  Its
   --  definition is a module that contains the declarations of a sample type;
   --  see Formal_Type in ada_strict.y.
      Def : Optional_Tree;
   begin
      if Is_Null (Formal) then
         return Null_Optional_Tree;
      end if;
      Def := Type_Decl.Tree (Tree_Ptr_Of (Formal).all).Type_Definition;
      if Is_Null (Def) or else Tree_Ptr_Of (Def).all not in Module.Tree then
         return Null_Optional_Tree;
      end if;
      declare
         Decls : constant Lists.List :=
           Module.Tree (Tree_Ptr_Of (Def).all).Module_Exports;
      begin
         for I in 1 .. Lists.Length (Decls) loop
            if Not_Null (Module_In (Lists.Nth_Element (Decls, I))) then
               return Module_In (Lists.Nth_Element (Decls, I));
            end if;
         end loop;
      end;
      return Null_Optional_Tree;
   end Formal_Module;

   type Kind_Of_Type is (Not_Known, Not_Tagged, Known);

   procedure Get_Category
     (Sym : Sym_Ptr; Kind : out Kind_Of_Type; Category : out Category_Enum) is
   --  Find out how the type Sym is declared
      Unit : Optional_Tree;
   begin
      Kind := Not_Known;
      Category := Other_Type;
      if Sym = null or else Sym.Enclosing_Region = null
        or else not Is_Strict_Ada_Region (Sym.Enclosing_Region)
      then
         return;
      end if;
      Unit := Strict_Ada.Module_Of (Sym);
      if Is_Null (Unit) then
         Kind := Not_Tagged;
      else
         Category := Module.Tree (Tree_Ptr_Of (Unit).all).Category;
         if Category /= Other_Type then
            Kind := Known;
         end if;
      end if;
   end Get_Category;

   function Category_Of (Sym : Sym_Ptr) return Category_Enum is
      Kind : Kind_Of_Type;
      Result : Category_Enum;
   begin
      Get_Category (Sym, Kind, Result);
      return Result;
   end Category_Of;

   function Is_Limited (Sym : Sym_Ptr) return Boolean is
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Depth loop
         case Category_Of (Next) is
            when Other_Type | Nonlimited_Interface | Record_Type =>
               return False;
            when Limited_Interface | Synchronized_Interface | Task_Interface
               | Protected_Interface =>
               return I = 1;
            when Limited_Record_Type | Limited_Extension
               | Limited_Private_Extension | Synchronized_Private_Extension
               | Task_Type | Protected_Type =>
               return True;
            when Extension | Private_Extension =>
               Next := Strict_Ada.Declared_Type
                 (Strict_Ada.Record_Parent (Next));
         end case;
      end loop;
      return False;
   end Is_Limited;

   function Is_Task_Type (Sym : Sym_Ptr) return Boolean is
     (Category_Of (Sym) in
        Task_Type | Synchronized_Interface | Task_Interface);

   function Has_Progenitors (Sym : Sym_Ptr) return Boolean is
   --  Return True for a task or protected type that is tagged
     (Not_Null (Module.Tree (Tree_Ptr_Of
        (Strict_Ada.Module_Of (Sym)).all).Extends_Interface));

   function Is_Synchronized_Tagged (Sym : Sym_Ptr) return Boolean is
     (case Category_Of (Sym) is
         when Synchronized_Interface .. Protected_Interface
            | Synchronized_Private_Extension => True,
         when Task_Type | Protected_Type => Has_Progenitors (Sym),
         when others => False);

   function Marks (Unit : Module.Tree) return Lists.List is
   --  Return the names of the parent, if any, and of the progenitors
      Result : Lists.List;

      procedure Add (Item : Optional_Tree) is
      begin
         if Not_Null (Item) then
            Lists.Append
              (Result,
               (if Tree_Ptr_Of (Item).all in Param_Decl.Tree
                then Strict_Ada.Param_Type (Item) else Item));
         end if;
      end Add;
   begin
      Add (Unit.Extends_Interface);
      for I in 1 .. Lists.Length (Unit.Implements_Interfaces) loop
         Add (Lists.Nth_Element (Unit.Implements_Interfaces, I));
      end loop;
      return Result;
   end Marks;

   function Type_Named (Mark : Optional_Tree; From : Region_Ptr)
     return Sym_Ptr is
   --  Return the type that Mark, in region From, denotes, or null.  By now
   --  all types of From are known, so if Mark finds one that is declared
   --  after it, then look for one that this hides.
      use Source_Positions;
      use type Strings.U_String_Index;
      Result : Sym_Ptr := Strict_Ada.Type_Symbol (Mark, From);
      Pos : Source_Position;
   begin
      if Result /= null and then Result.Enclosing_Region = From
        and then Tree_Ptr_Of (Qualifier.Unqualified_Tree (Mark)).all
          in Identifier.Tree
      then
         Pos := Find_Source_Pos (Mark);
         if Pos.File = Result.Source_Pos.File
           and then (Pos.Line < Result.Source_Pos.Line
                     or else (Pos.Line = Result.Source_Pos.Line
                              and then Pos.Col < Result.Source_Pos.Col))
           and then Strict_Ada.Type_Symbol (Mark, From.Enclosing_Region) /= null
         then
            Result := Strict_Ada.Type_Symbol (Mark, From.Enclosing_Region);
         end if;
      end if;
      return Strict_Ada.Declared_Type (Result);
   end Type_Named;

   procedure Add_Interfaces
     (Sym : Sym_Ptr; To : in out Sym_Vectors.Vector; Depth : Natural := 0) is
   --  Add Sym, if it is an interface, and all interfaces that it descends from
   begin
      if Sym = null or else Depth > Max_Depth then
         return;
      end if;
      if Category_Of (Sym) in Interface_Category then
         if To.Contains (Sym) then
            return;
         end if;
         To.Append (Sym);
      end if;
      if Is_Null (Strict_Ada.Module_Of (Sym)) then
         return;
      end if;
      Add_Interfaces
        (Strict_Ada.Declared_Type (Strict_Ada.Record_Parent (Sym)), To,
         Depth + 1);
      for I in 1 .. Strict_Ada.Num_Progenitors (Sym) loop
         Add_Interfaces (Strict_Ada.Progenitor (Sym, I), To, Depth + 1);
      end loop;
   end Add_Interfaces;

   function Interfaces_Of (Unit : Module.Tree; From : Region_Ptr)
     return Sym_Vectors.Vector is
   --  Return the interfaces that a type declared in From is derived from
      Its_Marks : constant Lists.List := Marks (Unit);
   begin
      return Result : Sym_Vectors.Vector do
         for I in 1 .. Lists.Length (Its_Marks) loop
            Add_Interfaces
              (Type_Named (Lists.Nth_Element (Its_Marks, I), From), Result);
         end loop;
      end return;
   end Interfaces_Of;

   function Image (Category : Interface_Category) return String is
     (case Category is
         when Nonlimited_Interface   => "a nonlimited interface",
         when Limited_Interface      => "a limited interface",
         when Synchronized_Interface => "a synchronized interface",
         when Task_Interface         => "a task interface",
         when Protected_Interface    => "a protected interface");

   function Name_Of (Unit : Module.Tree) return String is
   --  The name of a type; the type of a single task T is T@Unit
      Name : constant String := Subtree_Image (Unit.Name);
   begin
      for I in Name'Range loop
         if Name (I) = '@' then
            return Name (Name'First .. I - 1);
         end if;
      end loop;
      return Name;
   end Name_Of;

   procedure Check_Derivation (Unit : Module.Tree; From : Region_Ptr) is
   --  Check the parent and the progenitors of a type
      Its_Marks : constant Lists.List := Marks (Unit);
      Has_Error : Boolean := False;
      First_Progenitor : constant Positive :=
        (if Unit.Category in Extension .. Synchronized_Private_Extension
         then 2 else 1);

      procedure Error (Mark : Optional_Tree; Message : String) is
      begin
         Has_Error := True;
         Sem_Error (Mark, Message);
      end Error;

      function Has_Limited_Parent return Boolean is
        (Unit.Category in Extension | Private_Extension
         and then
           Category_Of (Type_Named (Lists.Nth_Element (Its_Marks, 1), From))
             not in Interface_Category
         and then
           Is_Limited (Type_Named (Lists.Nth_Element (Its_Marks, 1), From)));

      Must_Be_Limited : constant Boolean :=
        Unit.Category in Limited_Interface .. Protected_Interface
            | Limited_Extension | Limited_Private_Extension
            | Synchronized_Private_Extension | Task_Type | Protected_Type
          or else (not Lists.Is_Empty (Its_Marks)
                   and then Has_Limited_Parent);

      procedure Check_Interface
        (Mark : Optional_Tree; Name : String; Category : Interface_Category)
      is
      --  Mark, which denotes the interface Name, is the parent or a progenitor
         function Allowed return String is
         --  What can be derived from it
           (case Category is
               when Task_Interface =>
                 "task interfaces, task types and private extensions",
               when Protected_Interface =>
                 "protected interfaces, protected types and private "
                 & "extensions",
               when others =>
                 "synchronized, task and protected interfaces, task and "
                 & "protected types, and private extensions");
      begin
         case Category is
            when Nonlimited_Interface =>
               if Must_Be_Limited then
                  Error
                    (Mark, "a limited type cannot be derived from " & Name
                     & ", which is a nonlimited interface");
               end if;
               return;
            when Limited_Interface =>
               return;
            when Synchronized_Interface =>
               if Unit.Category in Synchronized_Interface
                 .. Protected_Interface | Task_Type | Protected_Type
               then
                  return;
               end if;
            when Task_Interface =>
               if Unit.Category in Task_Interface | Task_Type then
                  return;
               end if;
            when Protected_Interface =>
               if Unit.Category in Protected_Interface | Protected_Type then
                  return;
               end if;
         end case;
         if Unit.Category = Synchronized_Private_Extension then
            null;
         elsif Unit.Category in Private_Extension .. Limited_Private_Extension
         then
            Error
              (Mark, "a private extension of " & Name & ", which is "
               & Image (Category) & ", must include ""synchronized""");
         else
            Error
              (Mark, "only " & Allowed & " can be derived from " & Name
               & ", which is " & Image (Category));
         end if;
      end Check_Interface;
   begin
      for I in 1 .. Lists.Length (Its_Marks) loop
         declare
            Mark : constant Optional_Tree := Lists.Nth_Element (Its_Marks, I);
            Sym  : constant Sym_Ptr := Type_Named (Mark, From);
            Kind : Kind_Of_Type;
            Category : Category_Enum;
         begin
            Get_Category (Sym, Kind, Category);
            if Kind = Not_Known then
               null;
            elsif Category in Interface_Category then
               Check_Interface (Mark, Sym_Name (Sym), Category);
            elsif I >= First_Progenitor then
               Error (Mark, Sym_Name (Sym) & " is not an interface");
            elsif Unit.Category = Synchronized_Private_Extension then
               Error
                 (Mark, "the ancestor of a synchronized private extension "
                  & "must be a limited interface");
            elsif Is_Synchronized_Tagged (Sym) then
               Error
                 (Mark, "a type cannot be derived from " & Sym_Name (Sym)
                  & ", which is a synchronized tagged type");
            end if;
         end;
      end loop;

      if not Has_Error and then Lists.Length (Its_Marks) > 1 then
         declare
            Ancestors : constant Sym_Vectors.Vector :=
              Interfaces_Of (Unit, From);
         begin
            if (for some Sym of Ancestors =>
                  Category_Of (Sym) = Task_Interface)
              and then (for some Sym of Ancestors =>
                          Category_Of (Sym) = Protected_Interface)
            then
               Sem_Error
                 (Unit.Name, Name_Of (Unit) & " cannot be derived from both a "
                  & "task interface and a protected interface");
            end if;
         end;
      end if;
   end Check_Derivation;

   procedure Check_Views
     (Partial, Full : Module.Tree; Sym : Sym_Ptr; From : Region_Ptr) is
   --  Check that the full view Sym agrees with the tagged partial view,
   --  RM 7.3 (7.1/2)
      Partial_Interfaces : constant Sym_Vectors.Vector :=
        Interfaces_Of (Partial, From);
      Full_Interfaces : constant Sym_Vectors.Vector :=
        Interfaces_Of (Full, From);
      Name : constant String := Name_Of (Full);
   begin
      if not Full.Is_Tagged then
         Sem_Error
           (Full.Name, "the full view of " & Name & " must be tagged, since "
            & "its partial view is");
         return;
      elsif Full.Category in Interface_Category then
         Sem_Error
           (Full.Name, "an interface cannot be the full view of a private "
            & "type");
         return;
      elsif Partial.Category = Synchronized_Private_Extension then
         if not Is_Synchronized_Tagged (Sym) then
            Sem_Error
              (Full.Name, "the full view of " & Name & " must be a task or "
               & "protected type that is derived from an interface, since its "
               & "partial view is synchronized");
            return;
         end if;
      elsif Is_Synchronized_Tagged (Sym) then
         Sem_Error
           (Full.Name, "the partial view of " & Name & " must be a private "
            & "extension with ""synchronized"", since the full view is "
            & "derived from an interface");
         return;
      end if;
      for Item of Full_Interfaces loop
         if not Partial_Interfaces.Contains (Item) then
            Sem_Error
              (Full.Name, "the full view of " & Name & " is derived from "
               & "interface " & Sym_Name (Item) & ", but its partial view is "
               & "not");
            return;
         end if;
      end loop;
      for Item of Partial_Interfaces loop
         if not Full_Interfaces.Contains (Item) then
            Sem_Error
              (Full.Name, "the partial view of " & Name & " is derived from "
               & "interface " & Sym_Name (Item) & ", but its full view is "
               & "not");
            return;
         end if;
      end loop;
   end Check_Views;

   procedure Check_Actual
     (Formal : Module.Tree; T : Type_Decl.Tree; From : Region_Ptr;
      Is_Ok : out Boolean) is
   --  Is_Ok is False if there was something to report.  T gives the actual type for a formal type of a generic unit
      Actual : constant Sym_Ptr := Type_Named (T.Type_Definition, From);
      Kind : Kind_Of_Type;
      Category : Category_Enum;
      Actual_Interfaces : Sym_Vectors.Vector;
   begin
      Is_Ok := True;
      Get_Category (Actual, Kind, Category);
      if Kind = Not_Known
        or else
          Formal.Category not in Interface_Category
            | Private_Extension .. Synchronized_Private_Extension
      then
         return;
      end if;
      if Formal.Category in Interface_Category
        and then Category /= Formal.Category
      then
         Is_Ok := False;
         Sem_Error
           (T.Type_Definition, Actual_Types.What (T)
            & " must be " & Image (Formal.Category));
         return;
      elsif Formal.Category = Synchronized_Private_Extension
        and then not Is_Synchronized_Tagged (Actual)
      then
         Is_Ok := False;
         Sem_Error
           (T.Type_Definition, Actual_Types.What (T)
            & " must be a synchronized tagged type");
         return;
      end if;
      Add_Interfaces (Actual, Actual_Interfaces);
      for Item of Interfaces_Of (Formal, From) loop
         if not Actual_Interfaces.Contains (Item) then
            Is_Ok := False;
            Sem_Error
              (T.Type_Definition, Actual_Types.What (T)
               & " must be derived from interface " & Sym_Name (Item));
            return;
         end if;
      end loop;
   end Check_Actual;

   function Is_Hidden (Name : String) return Boolean is
     (for some C of Name => C in '@' | '$' | '#');
   --  Return True for an entity that the parser has added

   function Is_Class_Wide (Mark : Optional_Tree) return Boolean is
     (Tree_Ptr_Of (Mark).all in Qualifier.Tree
      and then Qualifier.Tree (Tree_Ptr_Of (Mark).all).Qualifiers
        (Qualifier.Is_Polymorphic));

   function Designated_Mark (Mark : Optional_Tree) return Optional_Tree is
      Def : constant Optional_Tree := Qualifier.Unqualified_Tree (Mark);
      Prefix : Optional_Tree;
   begin
      if Is_Null (Def) or else Tree_Ptr_Of (Def).all not in Qualified_Name.Tree
        or else Subtree_Image
          (Qualified_Name.Tree (Tree_Ptr_Of (Def).all).Id) /= "Access_Type"
      then
         return Null_Optional_Tree;
      end if;
      Prefix := Qualified_Name.Tree (Tree_Ptr_Of (Def).all).Prefix;
      return
        (if Is_Null (Prefix)
           or else Tree_Ptr_Of (Prefix).all not in Invocation.Tree
           or else Lists.Length
             (Invocation.Tree (Tree_Ptr_Of (Prefix).all).Operands) /= 1
         then Null_Optional_Tree
         else Lists.Nth_Element
           (Invocation.Tree (Tree_Ptr_Of (Prefix).all).Operands, 1));
   end Designated_Mark;

   ------------------- Overriding and implementing -------------------

   type Match is (Different, Not_Known, Type_Conformant, Subtype_Conformant);
   --  How two profiles, or the types of two parameters, agree

   function Lower (S : String) return String
     renames Ada.Characters.Handling.To_Lower;

   function Same_Subtype (Left, Right : Sym_Ptr) return Boolean is
   --  Return True unless it is certain that two subtypes of the same type do
   --  not match statically (4.9.1)
      use type Strict_Ada.Value_Set;
      use type Strict_Ada.Static_Integer;
      L_Values, R_Values : Strict_Ada.Static_Subtype;

      function Differs (Values : Strict_Ada.Value_Set; Other : Sym_Ptr)
        return Boolean is
      --  Return True if Other is a type whose range is not known, such as
      --  Integer, and Values are certainly not all of its values
        (Other = Strict_Ada.Declared_Type (Other)
         and then not Values.Is_Empty
         and then Values.First_Element.Low > -2 ** 31);

      function Standard_Subtype (Sym : Sym_Ptr) return String is
      --  Return the name of such a subtype of Integer.  Its values are not
      --  known here.
        (if Is_Strict_Ada_Region (Sym.Enclosing_Region) then ""
         elsif Lower (Sym_Name (Sym)) in "integer" | "natural" | "positive"
         then Lower (Sym_Name (Sym)) else "");
   begin
      if Left = Right then
         return True;
      elsif Standard_Subtype (Left) /= ""
        and then Standard_Subtype (Right) /= ""
      then
         return Standard_Subtype (Left) = Standard_Subtype (Right);
      end if;
      L_Values := Strict_Ada.Static_Values (Left);
      R_Values := Strict_Ada.Static_Values (Right);
      return
        (if L_Values.Is_Known and then R_Values.Is_Known
         then L_Values.Values = R_Values.Values
         elsif L_Values.Is_Known then not Differs (L_Values.Values, Right)
         elsif R_Values.Is_Known then not Differs (R_Values.Values, Left)
         else True);
   end Same_Subtype;

   function Is_Integer (Sym : Sym_Ptr) return Boolean is
   --  Return True for Integer and for the subtypes of it in Standard, which
   --  Declared_Type returns as well
     (Sym /= null and then not Is_Strict_Ada_Region (Sym.Enclosing_Region)
      and then Lower (Sym_Name (Sym)) in "integer" | "natural" | "positive");

   function Compare_Types
     (Old_Mark : Optional_Tree; Old_From : Region_Ptr;
      New_Mark : Optional_Tree; New_From : Region_Ptr;
      Ancestor, Its_Type : Sym_Ptr) return Match is
   --  Compare the types of two parameters, where Its_Type, which is derived
   --  from Ancestor, takes its place

      function Is_Subprogram (Mark : Optional_Tree) return Boolean is
        (Not_Null (Qualifier.Unqualified_Tree (Mark))
         and then Tree_Ptr_Of (Qualifier.Unqualified_Tree (Mark)).all
           in Operation.Tree);

      function Access_Kind (Mark : Optional_Tree) return String is
        (Subtree_Image (Invocation.Tree (Tree_Ptr_Of
           (Qualified_Name.Tree (Tree_Ptr_Of
              (Qualifier.Unqualified_Tree (Mark)).all).Prefix).all).Prefix));
      --  This depends on "access" or "access constant"

      Old_Sym, New_Sym, Old_Type, New_Type : Sym_Ptr;
   begin
      if Is_Null (Old_Mark) or else Is_Null (New_Mark) then
         return Not_Known;
      elsif Is_Subprogram (Old_Mark) or else Is_Subprogram (New_Mark) then
         return
           (if Is_Subprogram (Old_Mark) and then Is_Subprogram (New_Mark)
            then Not_Known else Different);
      elsif Not_Null (Designated_Mark (Old_Mark))
        or else Not_Null (Designated_Mark (New_Mark))
      then
         return
           (if Is_Null (Designated_Mark (Old_Mark))
              or else Is_Null (Designated_Mark (New_Mark))
              or else Access_Kind (Old_Mark) /= Access_Kind (New_Mark)
            then Different
            else Compare_Types
              (Designated_Mark (Old_Mark), Old_From,
               Designated_Mark (New_Mark), New_From, Ancestor, Its_Type));
      elsif Is_Class_Wide (Old_Mark) /= Is_Class_Wide (New_Mark) then
         return Different;
      end if;
      Old_Sym := Strict_Ada.Type_Symbol (Old_Mark, Old_From);
      New_Sym := Strict_Ada.Type_Symbol (New_Mark, New_From);
      if Old_Sym = null or else New_Sym = null then
         return Not_Known;
      end if;
      Old_Type := Strict_Ada.Declared_Type (Old_Sym);
      New_Type := Strict_Ada.Declared_Type (New_Sym);
      if Is_Integer (Old_Type) and then Is_Integer (New_Type) then
         New_Type := Old_Type;
      end if;
      if Old_Type = Ancestor and then not Is_Class_Wide (Old_Mark) then
         return
           (if New_Type = Its_Type then Subtype_Conformant else Different);
      elsif Old_Type /= New_Type then
         return Different;
      else
         return
           (if Same_Subtype (Old_Sym, New_Sym) then Subtype_Conformant
            else Type_Conformant);
      end if;
   end Compare_Types;

   type Mode is (Mode_In, Mode_Out, Mode_In_Out);

   function Mode_Of (Param : Optional_Tree) return Mode is
     (case Param_Decl.Tree (Tree_Ptr_Of (Param).all).Kind is
         when Param_Decl.Out_Param | Param_Decl.Ref_Out_Param => Mode_Out,
         when Param_Decl.Var_Param | Param_Decl.Ref_Var_Param =>
           Mode_In_Out,
         when others => Mode_In);

   function Compare_Profiles
     (Old : Operation.Tree; Old_From : Region_Ptr;
      Op : Operation.Tree; From : Region_Ptr;
      Ancestor, Its_Type : Sym_Ptr; First : Positive := 1) return Match is
   --  Compare the profiles of two subprograms, but not the parameters before
   --  the one with the number First
      Result : Match := Subtype_Conformant;
      Count  : constant Natural := Lists.Length (Op.Operation_Inputs);
   begin
      if Lists.Length (Old.Operation_Inputs) /= Count
        or else Lists.Length (Old.Operation_Outputs) /=
          Lists.Length (Op.Operation_Outputs)
      then
         return Different;
      end if;
      for I in First .. Count loop
         declare
            Old_Param : constant Optional_Tree :=
              Lists.Nth_Element (Old.Operation_Inputs, I);
            New_Param : constant Optional_Tree :=
              Lists.Nth_Element (Op.Operation_Inputs, I);
         begin
            Result := Match'Min (Result, Compare_Types
              (Strict_Ada.Param_Type (Old_Param), Old_From,
               Strict_Ada.Param_Type (New_Param), From, Ancestor, Its_Type));
            if Mode_Of (Old_Param) /= Mode_Of (New_Param)
              or else not Unconstrained.Params_Match
                (Old_Param, Old_From, New_Param, From)
            then
               Result := Match'Min (Result, Type_Conformant);
            end if;
         end;
      end loop;
      for I in 1 .. Lists.Length (Op.Operation_Outputs) loop
         Result := Match'Min (Result, Compare_Types
           (Strict_Ada.Param_Type
              (Lists.Nth_Element (Old.Operation_Outputs, I)), Old_From,
            Strict_Ada.Param_Type
              (Lists.Nth_Element (Op.Operation_Outputs, I)), From,
            Ancestor, Its_Type));
      end loop;
      return Result;
   end Compare_Profiles;

   function Have_Same_Values (Left, Right : Sym_Ptr) return Boolean
     renames Same_Subtype;

   function Have_Same_Mode (Left, Right : Optional_Tree) return Boolean is
     (Mode_Of (Left) = Mode_Of (Right));

   function Num_Marks (Op : Operation.Tree) return Natural is
     (Lists.Length (Op.Operation_Inputs) + Lists.Length (Op.Operation_Outputs));

   function Nth_Type
     (Op : Operation.Tree; From : Region_Ptr; N : Positive) return Sym_Ptr is
   --  Return the type of the Nth parameter or of the result, or the type that
   --  it designates.  Return null if that is not known, or is class-wide.
      Param : constant Optional_Tree :=
        (if N <= Lists.Length (Op.Operation_Inputs)
         then Lists.Nth_Element (Op.Operation_Inputs, N)
         else Lists.Nth_Element
           (Op.Operation_Outputs, N - Lists.Length (Op.Operation_Inputs)));
      Mark : Optional_Tree := Strict_Ada.Param_Type (Param);
   begin
      if Not_Null (Mark) and then Not_Null (Designated_Mark (Mark)) then
         Mark := Designated_Mark (Mark);
      end if;
      return
        (if Is_Null (Mark) or else Is_Class_Wide (Mark) then null
         else Type_Named (Mark, From));
   end Nth_Type;

   function Has_Type (Op : Operation.Tree; From : Region_Ptr; Sym : Sym_Ptr)
     return Boolean is
     (for some I in 1 .. Num_Marks (Op) => Nth_Type (Op, From, I) = Sym);

   function Op_Of (Sym : Sym_Ptr) return Tree_Ptr is
     (Tree_Ptr_Of (Sym.Definition));

   function Is_Operation (Sym : Sym_Ptr) return Boolean is
     (Sym.Kind = Operation_Sym_Kind and then Not_Null (Sym.Definition)
      and then Op_Of (Sym).all in Operation.Tree);

   function Is_Primitive (Sym, Its_Type : Sym_Ptr) return Boolean is
   --  Return True if Sym is a primitive subprogram of Its_Type that is
   --  declared in a package specification.  Others can be primitive only if
   --  they override one of these.  A subprogram that is declared in a generic
   --  package is not primitive for a formal type.
     (Is_Operation (Sym)
      and then Op_Of (Sym).Place /= Elsewhere
      and then Not_Null (Its_Type.Definition)
      and then Tree_Ptr_Of (Its_Type.Definition).Place /= Elsewhere
      and then Has_Type
        (Operation.Tree (Op_Of (Sym).all), Sym.Enclosing_Region, Its_Type));

   function Name_In (Region : Region_Ptr; Lower_Name : String)
     return Strings.U_String is
   --  Return the name in Region that is equal to Lower_Name except for case
   begin
      for I in 1 .. Num_Symbols_In_Region (Region) loop
         if Lower (Sym_Name (Nth_Symbol_In_Region (Region, I))) = Lower_Name
         then
            return Nth_Symbol_In_Region (Region, I).Str;
         end if;
      end loop;
      return Strings.Null_U_String;
   end Name_In;

   procedure Visit_Inherited
     (Its_Type : Sym_Ptr; Lower_Name : String;
      Action : not null access procedure (Old, Ancestor : Sym_Ptr);
      Is_Complete : out Boolean)
   is
   --  Call Action for the primitive subprograms with the given name of each
   --  ancestor of Its_Type.  Set Is_Complete to False if one of these is not
   --  declared in strict Ada.
      Seen : Sym_Vectors.Vector;

      procedure Visit_Ancestors (Sym : Sym_Ptr; Depth : Natural);

      procedure Visit (Sym : Sym_Ptr; Depth : Natural) is
         Old : Sym_Ptr;
      begin
         if Sym = null or else Sym = Its_Type or else Seen.Contains (Sym) then
            return;
         elsif Sym.Enclosing_Region = null or else Depth > Max_Depth
           or else not Is_Strict_Ada_Region (Sym.Enclosing_Region)
         then
            if Not_Null (Strict_Ada.Module_Of (Its_Type)) then
               Is_Complete := False;
            end if;
            return;
         end if;
         Seen.Append (Sym);
         Old := Lookup_In_Region
           (Sym.Enclosing_Region, Name_In (Sym.Enclosing_Region, Lower_Name));
         while Old /= null loop
            if Is_Primitive (Old, Sym) then
               Action (Old, Sym);
            end if;
            Old := Next_Homonym_In_Region (Old);
         end loop;
         Visit_Ancestors (Sym, Depth + 1);
      end Visit;

      procedure Visit_Ancestors (Sym : Sym_Ptr; Depth : Natural) is
      begin
         Visit
           (Strict_Ada.Declared_Type (Strict_Ada.Record_Parent (Sym)), Depth);
         for I in 1 .. Strict_Ada.Num_Progenitors (Sym) loop
            Visit (Strict_Ada.Progenitor (Sym, I), Depth);
         end loop;
      end Visit_Ancestors;
   begin
      Is_Complete := True;
      Visit_Ancestors (Its_Type, 0);
   end Visit_Inherited;

   type Synchronization_Kind is
     (Not_Specified, Optional_Kind, By_Entry, By_Protected_Procedure);

   function Kind_Image (Kind : Synchronization_Kind) return String is
     (case Kind is
         when Not_Specified          => "",
         when Optional_Kind          => "Optional",
         when By_Entry               => "By_Entry",
         when By_Protected_Procedure => "By_Protected_Procedure");

   function Synchronization_Of (Op : Operation.Tree)
     return Synchronization_Kind is
   --  Return the value of the aspect Synchronization that is given for Op
   begin
      for I in 1 .. Lists.Length (Op.Aspects) loop
         declare
            Item : Reference.Tree renames Reference.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Op.Aspects, I)).all);
         begin
            if Lower (Subtree_Image (Item.Key)) = "synchronization" then
               for Kind in Optional_Kind .. By_Protected_Procedure loop
                  if Lower (Subtree_Image (Item.Referent)) =
                    Lower (Kind_Image (Kind))
                  then
                     return Kind;
                  end if;
               end loop;
            end if;
         end;
      end loop;
      return Not_Specified;
   end Synchronization_Of;

   procedure Check_Synchronization
     (Op : Operation.Tree; Inherited : Synchronization_Kind) is
   --  Check that the aspect of Op is that of what it overrides or implements,
   --  RM 9.5
      Own : constant Synchronization_Kind := Synchronization_Of (Op);
   begin
      if Own /= Not_Specified
        and then Inherited in By_Entry | By_Protected_Procedure
        and then Own /= Inherited
      then
         Sem_Error
           (Op.Name, "Synchronization must be " & Kind_Image (Inherited)
            & " here, as for the inherited procedure");
      end if;
   end Check_Synchronization;

   function Unit_Prefix (Its_Type : Sym_Ptr) return String is
   --  Return the start of the names of the operations of a task or protected
   --  unit; see Unit_Entity in ada_strict.y
      Name   : constant String := Sym_Name (Its_Type);
      Suffix : constant String := "@Unit";
   begin
      return
        (if Name'Length > Suffix'Length
           and then Ada.Strings.Fixed.Tail (Name, Suffix'Length) = Suffix
         then Name (Name'First .. Name'Last - Suffix'Length) else Name)
        & "@Op@";
   end Unit_Prefix;

   procedure Check_Implemented
     (Op : Operation.Tree; From : Region_Ptr; Its_Type : Sym_Ptr) is
   --  Op is a primitive subprogram of Its_Type that is declared outside of
   --  the task or protected unit.  Check that it cannot be mistaken for an
   --  operation of the unit, RM 9.1 (9.8/2), 9.4 (11.7/2).
      Unit_Op : Sym_Ptr;
   begin
      if Category_Of (Its_Type) not in Task_Type | Protected_Type
        or else not Has_Progenitors (Its_Type)
        or else Lists.Is_Empty (Op.Operation_Inputs)
        or else Nth_Type (Op, From, 1) /= Its_Type
      then
         return;
      end if;
      Unit_Op := Lookup_In_Region
        (Its_Type.Enclosing_Region, Strings.String_Lookup
           (Unit_Prefix (Its_Type) & Lower (Subtree_Image (Op.Name))));
      while Unit_Op /= null loop
         if Is_Operation (Unit_Op)
           and then Compare_Profiles
             (Operation.Tree (Op_Of (Unit_Op).all), Unit_Op.Enclosing_Region,
              Op, From, null, Its_Type, First => 2) >= Type_Conformant
         then
            Sem_Error
              (Op.Name, "a call " & Sym_Name (Its_Type)
               & "_Object." & Subtree_Image (Op.Name) & " would be ambiguous, "
               & "since the "
               & (if Category_Of (Its_Type) = Task_Type then "task"
                  else "protected")
               & " type has an operation with the same profile");
            return;
         end if;
         Unit_Op := Next_Homonym_In_Region (Unit_Op);
      end loop;
   end Check_Implemented;

   function Is_Type_Region (Region : Region_Ptr) return Boolean is
   --  Return True for the region of the components of a type.  It has copies
   --  of the primitive subprograms.
     (Region = null
      or else
        (Region.Associated_Symbol /= null
         and then Not_Null (Region.Associated_Symbol.Definition)
         and then Tree_Ptr_Of (Region.Associated_Symbol.Definition).all
           in Module.Tree
         and then Module.Tree (Tree_Ptr_Of
           (Region.Associated_Symbol.Definition).all).Treat_As_Type));

   procedure Check_Overriding
     (Op_Sym : Sym_Ptr; Op : Operation.Tree; From : Region_Ptr) is
   --  Check the overriding indicator of the subprogram Op (8.3.1), and that it
   --  conforms with what it overrides (3.9.2 (10))
      Best : Match := Different;
      --  How well it agrees with an inherited subprogram
      Its_Type : Sym_Ptr;
      Num_Types : Natural := 0;
      Is_Wrong, Is_Unknown, Is_Synchronized : Boolean := False;
      Inherited : Synchronization_Kind := Not_Specified;

      procedure Look_At (Old, Ancestor : Sym_Ptr) is
         Old_Op : Operation.Tree renames Operation.Tree (Op_Of (Old).all);
         Result : Match;
      begin
         if Old = Op_Sym then
            return;
         end if;
         Result := Compare_Profiles
           (Old_Op, Old.Enclosing_Region, Op, From, Ancestor, Its_Type);
         Best := Match'Max (Best, Result);
         if Result = Type_Conformant then
            Is_Wrong := True;
         end if;
         if Result >= Type_Conformant
           and then Inherited not in By_Entry | By_Protected_Procedure
           and then Synchronization_Of (Old_Op) /= Not_Specified
         then
            Inherited := Synchronization_Of (Old_Op);
         end if;
      end Look_At;

      Name : constant String := Sym_Name (Op_Sym);
      Is_Complete : Boolean;
   begin
      for I in 1 .. Num_Marks (Op) loop
         Its_Type := Nth_Type (Op, From, I);
         if Its_Type /= null and then Its_Type.Enclosing_Region /= null
           and then Its_Type.Enclosing_Region.Syms = From.Syms
           and then
             (for all J in 1 .. I - 1 => Nth_Type (Op, From, J) /= Its_Type)
         then
            Num_Types := Num_Types + 1;
            Is_Synchronized := Is_Synchronized
              or else Is_Synchronized_Tagged (Its_Type);
            Is_Wrong := False;
            Visit_Inherited
              (Its_Type, Lower (Name), Look_At'Access, Is_Complete);
            Is_Unknown := Is_Unknown or else not Is_Complete;
            if Is_Wrong and then Not_Null (Strict_Ada.Module_Of (Its_Type))
              and then Module.Tree
                (Tree_Ptr_Of (Strict_Ada.Module_Of (Its_Type)).all).Is_Tagged
            then
               Sem_Error
                 (Op.Name, Name & " overrides an inherited subprogram, but the "
                  & "modes or subtypes of the parameters are not the same");
               return;
            end if;
            Check_Implemented (Op, From, Its_Type);
            if Synchronization_Of (Op) = By_Protected_Procedure
              and then Category_Of (Its_Type) = Task_Interface
            then
               Sem_Error
                 (Op.Name, "Synchronization cannot be By_Protected_Procedure "
                  & "for a primitive procedure of a task interface");
               return;
            elsif not Op.Is_Abstract
              and then Category_Of (Its_Type) in Task_Type | Protected_Type
              and then
                (Synchronization_Of (Op) in By_Entry | By_Protected_Procedure
                 or else
                   (Synchronization_Of (Op) = Not_Specified
                    and then Inherited in By_Entry | By_Protected_Procedure))
            then
               Sem_Error
                 (Op.Name, Name & " must be implemented by "
                  & (if Synchronization_Of (Op) = By_Entry
                       or else Inherited = By_Entry
                     then "an entry" else "a protected procedure")
                  & ", since its Synchronization is "
                  & Kind_Image
                      (if Synchronization_Of (Op) = Not_Specified
                       then Inherited else Synchronization_Of (Op)));
               return;
            end if;
         end if;
      end loop;

      Check_Synchronization (Op, Inherited);
      if Synchronization_Of (Op) /= Not_Specified and then not Is_Synchronized
      then
         Sem_Error
           (Op.Name, "Synchronization can only be specified for a primitive "
            & "procedure of a synchronized tagged type");
         return;
      end if;
      case Op.Indicator is
         when Operation.Unspecified =>
            null;
         when Operation.Overriding_Op =>
            if Best = Different and then not Is_Unknown
              and then Name (Name'First) /= '"'
            then
               Sem_Error
                 (Op.Name, Name & " does not override an inherited "
                  & "subprogram");
            end if;
         when Operation.Not_Overriding_Op =>
            if Best >= Type_Conformant then
               Sem_Error
                 (Op.Name, Name & " overrides an inherited subprogram");
            end if;
      end case;
   end Check_Overriding;

   procedure Check_Unit_Operation
     (Op_Sym, Its_Type : Sym_Ptr; Its_Name : String; From : Region_Ptr) is
   --  Op_Sym is the entry or protected subprogram Its_Name of the unit
   --  Its_Type.  Check its overriding indicator and the subprograms that it
   --  implements.
      Op : Operation.Tree renames Operation.Tree (Op_Of (Op_Sym).all);
      Is_Function : constant Boolean :=
        not Lists.Is_Empty (Op.Operation_Outputs);
      Best : Match := Different;
      Has_Error : Boolean := False;
      Inherited : Synchronization_Kind := Not_Specified;

      procedure Error (Message : String) is
      begin
         if not Has_Error then
            Sem_Error (Op.Name, Message);
         end if;
         Has_Error := True;
      end Error;

      procedure Look_At (Old, Ancestor : Sym_Ptr) is
         Old_Op : Operation.Tree renames Operation.Tree (Op_Of (Old).all);
         Result : Match;
      begin
         if Lists.Is_Empty (Old_Op.Operation_Inputs)
           or else Nth_Type (Old_Op, Old.Enclosing_Region, 1) /= Ancestor
         then
            return;
         end if;
         Result := Compare_Profiles
           (Old_Op, Old.Enclosing_Region, Op, From, Ancestor, Its_Type,
            First => 2);
         Best := Match'Max (Best, Result);
         if Result < Type_Conformant then
            return;
         end if;
         if Result = Type_Conformant then
            Error
              ("the modes or subtypes of the parameters of " & Its_Name
               & " are not those of the procedure of interface "
               & Sym_Name (Ancestor) & " that it implements");
         end if;
         if Category_Of (Its_Type) = Protected_Type then
            declare
               First : Param_Decl.Tree renames Param_Decl.Tree
                 (Tree_Ptr_Of
                    (Lists.Nth_Element (Old_Op.Operation_Inputs, 1)).all);
               Is_Variable : constant Boolean :=
                 (if Not_Null (Designated_Mark (First.Param_Type))
                  then Ada.Strings.Fixed.Index
                    (Subtree_Image (First.Param_Type), "Constant") = 0
                  else Param_Decl.Param_Is_Var (First.Kind));
            begin
               if Is_Variable = Is_Function then
                  Error
                    ("a protected "
                     & (if Is_Function then "function"
                        elsif Op.Is_Entry then "entry" else "procedure")
                     & " cannot implement " & Its_Name & " of interface "
                     & Sym_Name (Ancestor) & ", whose first parameter "
                     & (if Is_Function then "allows updates"
                        else "does not allow updates"));
               end if;
            end;
         end if;
         if Globals.Is_Used then
            declare
               Message : constant String := Globals.Implementation_Error
                 (Op_Sym, Old, Its_Name, Sym_Name (Ancestor));
            begin
               if Message /= "" then
                  Error (Message);
               end if;
            end;
         end if;
         case Synchronization_Of (Old_Op) is
            when Not_Specified | Optional_Kind =>
               null;
            when By_Entry =>
               Inherited := By_Entry;
               if not Op.Is_Entry then
                  Error
                    (Its_Name & " must be an entry, since Synchronization is "
                     & "By_Entry for the inherited procedure");
               end if;
            when By_Protected_Procedure =>
               Inherited := By_Protected_Procedure;
               if Op.Is_Entry then
                  Error
                    (Its_Name & " must be a protected procedure, since "
                     & "Synchronization is By_Protected_Procedure for the "
                     & "inherited procedure");
               end if;
         end case;
      end Look_At;

      Is_Complete : Boolean;
   begin
      if (for some I in 1 .. Lists.Length (Op.Operation_Inputs) =>
            Subtree_Image (Param_Decl.Tree (Tree_Ptr_Of
              (Lists.Nth_Element (Op.Operation_Inputs, I)).all).Name) =
                "Family@")
      then
         --  An entry family does not implement anything
         Is_Complete := True;
      else
         Visit_Inherited
           (Its_Type, Lower (Its_Name), Look_At'Access, Is_Complete);
      end if;
      if Has_Error then
         return;
      end if;
      Check_Synchronization (Op, Inherited);
      if Synchronization_Of (Op) = By_Entry and then not Op.Is_Entry then
         Error
           ("Synchronization cannot be By_Entry for a protected procedure");
      elsif Synchronization_Of (Op) = By_Protected_Procedure
        and then Op.Is_Entry
      then
         Error
           ("Synchronization cannot be By_Protected_Procedure for an entry");
      elsif Op.Indicator = Operation.Overriding_Op and then Best = Different
        and then Is_Complete
      then
         Error (Its_Name & " does not implement an inherited subprogram");
      elsif Op.Indicator = Operation.Not_Overriding_Op
        and then Best >= Type_Conformant
      then
         Error (Its_Name & " implements an inherited subprogram");
      end if;
   end Check_Unit_Operation;

   procedure Check_All_Overridden
     (T : Type_Decl.Tree; Its_Type : Sym_Ptr; From : Region_Ptr) is
   --  Check that Its_Type, which is not abstract, overrides or implements the
   --  abstract subprograms that it inherits, and for a nonnull extension also
   --  the functions with a controlling result, RM 3.9.3 (4-6)
      Seen : Sym_Vectors.Vector;
      Has_Error : Boolean := False;

      Unit : Module.Tree renames
        Module.Tree (Tree_Ptr_Of (Strict_Ada.Module_Of (Its_Type)).all);

      function Has_Component (Items : Lists.List) return Boolean is
        (for some I in 1 .. Lists.Length (Items) =>
           Not_Null (Lists.Nth_Element (Items, I))
           and then Tree_Ptr_Of (Lists.Nth_Element (Items, I)).all
             in Obj_Decl.Tree
           and then not Is_Hidden (Subtree_Image (Obj_Decl.Tree
             (Tree_Ptr_Of (Lists.Nth_Element (Items, I)).all).Name)));

      Is_Nonnull_Extension : constant Boolean :=
        Unit.Category in Extension | Limited_Extension
          and then
            (Has_Component (Unit.Module_Exports)
             or else Has_Component (Unit.Module_New_Exports)
             or else Has_Component (Unit.Class_Locals));

      function Descends_From
        (Sym, Ancestor : Sym_Ptr; Depth : Natural := 0) return Boolean is
      --  Return True if Ancestor is Sym or an ancestor of it
        (Sym /= null
         and then Depth <= Max_Depth
         and then
           (Sym = Ancestor
            or else Descends_From
              (Strict_Ada.Declared_Type (Strict_Ada.Record_Parent (Sym)),
               Ancestor, Depth + 1)
            or else
              (for some I in 1 .. Strict_Ada.Num_Progenitors (Sym) =>
                 Descends_From
                   (Strict_Ada.Progenitor (Sym, I), Ancestor, Depth + 1))));

      function Is_Implemented (Old, Ancestor : Sym_Ptr) return Boolean is
      --  Return True if there is, or might be, something for the subprogram
      --  Old of Ancestor that Its_Type can use
         Old_Op : Operation.Tree renames Operation.Tree (Op_Of (Old).all);
         Name   : constant String := Lower (Sym_Name (Old));
         Next   : Sym_Ptr := Its_Type;
         Op     : Sym_Ptr;
      begin
         for Depth in 0 .. Max_Depth loop
            if Next = null or else Next = Ancestor then
               return False;
            elsif Next.Enclosing_Region = null
              or else not Is_Strict_Ada_Region (Next.Enclosing_Region)
              or else Is_Null (Strict_Ada.Module_Of (Next))
            then
               return True;
            elsif Next /= Its_Type and then Old_Op.Is_Abstract
              and then not Strict_Ada.Is_Abstract_Type (Next)
              and then Category_Of (Next) not in Interface_Category
              and then Descends_From (Next, Ancestor)
            then
               return True;
            end if;
            Op := Lookup_In_Region
              (Next.Enclosing_Region, Name_In (Next.Enclosing_Region, Name));
            while Op /= null loop
               if not Is_Operation (Op)
                 or else
                   (Operation.Tree (Op_Of (Op).all).Indicator =
                      Operation.Overriding_Op
                    and then Has_Type
                      (Operation.Tree (Op_Of (Op).all), Op.Enclosing_Region,
                       Next))
               then
                  --  If the profile differs, then that is an error already
                  return True;
               elsif Op /= Old
                 and then Has_Type
                   (Operation.Tree (Op_Of (Op).all), Op.Enclosing_Region, Next)
                 and then Compare_Profiles
                   (Old_Op, Old.Enclosing_Region,
                    Operation.Tree (Op_Of (Op).all), Op.Enclosing_Region,
                    Ancestor, Next) /= Different
               then
                  return Next = Its_Type
                    or else not Operation.Tree (Op_Of (Op).all).Is_Abstract;
               end if;
               Op := Next_Homonym_In_Region (Op);
            end loop;
            if Category_Of (Next) in Task_Type | Protected_Type then
               Op := Lookup_In_Region
                 (Next.Enclosing_Region,
                  Strings.String_Lookup (Unit_Prefix (Next) & Name));
               while Op /= null loop
                  if Is_Operation (Op)
                    and then
                      (Operation.Tree (Op_Of (Op).all).Indicator =
                         Operation.Overriding_Op
                       or else Compare_Profiles
                         (Old_Op, Old.Enclosing_Region,
                          Operation.Tree (Op_Of (Op).all),
                          Op.Enclosing_Region, Ancestor, Next,
                          First => 2) /= Different)
                  then
                     return True;
                  end if;
                  Op := Next_Homonym_In_Region (Op);
               end loop;
            end if;
            Next := Strict_Ada.Declared_Type (Strict_Ada.Record_Parent (Next));
         end loop;
         return True;
      end Is_Implemented;

      function Has_Controlling_Result (Op : Operation.Tree; Sym : Sym_Ptr)
        return Boolean is
      --  An access result counts too
        (for some I in 1 .. Lists.Length (Op.Operation_Outputs) =>
           Nth_Type (Op, Sym.Enclosing_Region,
                     Lists.Length (Op.Operation_Inputs) + I) = Sym);

      procedure Visit_Ancestors (Sym : Sym_Ptr; Depth : Natural);

      procedure Visit (Sym : Sym_Ptr; Depth : Natural) is
      begin
         if Has_Error or else Sym = null or else Sym = Its_Type
           or else Seen.Contains (Sym) or else Sym.Enclosing_Region = null
           or else Depth > Max_Depth
           or else not Is_Strict_Ada_Region (Sym.Enclosing_Region)
         then
            return;
         end if;
         Seen.Append (Sym);
         for I in 1 .. Num_Symbols_In_Region (Sym.Enclosing_Region) loop
            declare
               Old : constant Sym_Ptr :=
                 Nth_Symbol_In_Region (Sym.Enclosing_Region, I);
            begin
               if Is_Primitive (Old, Sym)
                 and then not Is_Hidden (Sym_Name (Old))
                 and then
                   (Operation.Tree (Op_Of (Old).all).Is_Abstract
                    or else
                      (Is_Nonnull_Extension
                       and then Has_Controlling_Result
                         (Operation.Tree (Op_Of (Old).all), Sym)))
                 and then not Is_Implemented (Old, Sym)
               then
                  Sem_Error
                    (T.Name, Sym_Name (Old) & " of " & Sym_Name (Sym)
                     & " must be overridden, since it "
                     & (if Operation.Tree (Op_Of (Old).all).Is_Abstract
                        then "is abstract"
                        else "returns an object of the type"));
                  Has_Error := True;
                  exit;
               end if;
            end;
         end loop;
         Visit_Ancestors (Sym, Depth + 1);
      end Visit;

      procedure Visit_Ancestors (Sym : Sym_Ptr; Depth : Natural) is
      begin
         Visit
           (Strict_Ada.Declared_Type (Strict_Ada.Record_Parent (Sym)), Depth);
         for I in 1 .. Strict_Ada.Num_Progenitors (Sym) loop
            Visit (Strict_Ada.Progenitor (Sym, I), Depth);
         end loop;
      end Visit_Ancestors;
   begin
      Visit_Ancestors (Its_Type, 0);
   end Check_All_Overridden;

   procedure Check_Unit (Its_Type : Sym_Ptr; From : Region_Ptr) is
   --  Check the operations of a task or protected type
      Prefix : constant String := Unit_Prefix (Its_Type);

      function Original (Lower_Name : String) return String is
      --  Return the name with the capitals of the user, if it is known
         use type Strings.U_String;
         Result : constant Strings.U_String := Name_In (From, Lower_Name);
      begin
         return
           (if Result = Strings.Null_U_String then Lower_Name
            else Strings.To_String (Result));
      end Original;
   begin
      for I in 1 .. Num_Symbols_In_Region (From) loop
         declare
            Sym  : constant Sym_Ptr := Nth_Symbol_In_Region (From, I);
            Name : constant String := Sym_Name (Sym);
         begin
            if Name'Length > Prefix'Length
              and then Name (Name'First .. Name'First + Prefix'Length - 1) =
                Prefix
              and then not
                Is_Hidden (Name (Name'First + Prefix'Length .. Name'Last))
              and then Is_Operation (Sym)
            then
               Check_Unit_Operation
                 (Sym, Its_Type,
                  Original (Name (Name'First + Prefix'Length .. Name'Last)),
                  From);
            end if;
         end;
      end loop;
   end Check_Unit;

   function Is_Component_Of_Array (Name : Optional_Tree) return Boolean is
   --  Return True for the subtype T@Comp; see Declare_Array in ada_strict.y
      Image  : constant String := Subtree_Image (Name);
      Suffix : constant String := "@Comp";
   begin
      return Image'Length > Suffix'Length
        and then Image (Image'Last - Suffix'Length + 1 .. Image'Last) = Suffix;
   end Is_Component_Of_Array;

   function Is_Abstract (Mark : Optional_Tree; From : Region_Ptr)
     return Boolean is
     (Not_Null (Mark) and then not Is_Class_Wide (Mark)
      and then Type_Named (Mark, From) /= null
      and then Category_Of (Type_Named (Mark, From)) /= Other_Type
      and then Strict_Ada.Is_Abstract_Type (Type_Named (Mark, From))
      and then not Strict_Ada.Is_Class_Wide_Subtype
        (Strict_Ada.Type_Symbol (Mark, From)));

   procedure Check_Not_Abstract
     (Mark : Optional_Tree; From : Symbols.Region_Ptr; What : String) is
   begin
      if Is_Abstract (Mark, From) then
         Sem_Error
           (Mark, What & " cannot be the abstract type "
            & Sym_Name (Type_Named (Mark, From)));
      end if;
   end Check_Not_Abstract;

   procedure Check_Indexing_Aspect
     (Name : String; Aspect : Optional_Tree; From : Region_Ptr) is
   --  Name is that of a hidden constant.  Report the use of AI22-0136-1 if it
   --  gives an indexing aspect of a type that is not tagged.
      At_Suffix : constant Natural :=
        Natural'Max (Ada.Strings.Fixed.Index (Name, "@Constant_Indexing"),
                     Ada.Strings.Fixed.Index (Name, "@Variable_Indexing"));
      Sym : Sym_Ptr;
   begin
      if At_Suffix > 0 then
         Sym := Strict_Ada.Type_Symbol
           (Identifier.Make (Name (Name'First .. At_Suffix - 1),
                             Find_Source_Pos (Aspect)), From);
         if Sym /= null and then not Strict_Ada.Is_Tagged (Sym) then
            Ada_Issues.Log_Use ("AI22-0136-1", Find_Source_Pos (Aspect));
         end if;
      end if;
   end Check_Indexing_Aspect;

   procedure Check_Object (Obj : Obj_Decl.Tree; From : Symbols.Region_Ptr) is
   begin
      if Is_Hidden (Strings.To_String (Obj.Name.Str)) then
         Check_Indexing_Aspect
           (Strings.To_String (Obj.Name.Str), Obj.Obj_Value, From);
      end if;
      if Obj.Is_Ref or else Is_Hidden (Strings.To_String (Obj.Name.Str))
        or else (Obj.Is_Var and then Instances.Is_Any_Value (Obj.Obj_Value))
      then
         --  A renaming, a formal object of mode "in out" or something that
         --  the parser has added
         return;
      end if;
      Check_Not_Abstract
        (Obj.Obj_Type, From, "The type of an object or component");
   end Check_Object;

   procedure Check_Operation
     (Op_Sem : Info.Operation_Sem_Ptr; From : Symbols.Region_Ptr)
   is
      Op : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Op_Sem.Definition).all);

      function Interface_Of (Param : Optional_Tree) return Sym_Ptr is
      --  If the type of Param, or what it designates, is an interface that
      --  is declared in the same package, then return the interface
         Mark : Optional_Tree :=
           (if Tree_Ptr_Of (Param).all in Param_Decl.Tree
            then Strict_Ada.Param_Type (Param) else Param);
         Result : Sym_Ptr;
      begin
         if Is_Null (Mark) then
            return null;
         elsif Not_Null (Designated_Mark (Mark)) then
            Mark := Designated_Mark (Mark);
         end if;
         if Is_Class_Wide (Mark) then
            return null;
         end if;
         Result := Type_Named (Mark, From);
         return
           (if Result /= null and then Result.Enclosing_Region = From
              and then Category_Of (Result) in Interface_Category
            then Result else null);
      end Interface_Of;

      Result_Mark : Optional_Tree;
      Its_Interface : Sym_Ptr;
   begin
      if not Op.Is_Generic_Formal and then not Op.Is_Formal
        and then Op_Sem.Associated_Symbol /= null
        and then not Is_Type_Region (Op_Sem.Associated_Symbol.Enclosing_Region)
        and then not Is_Hidden (Sym_Name (Op_Sem.Associated_Symbol))
        and then Op.Operation_Kind in Operation.Operation_Specifier
        and then not Op.Is_Implementation
      then
         Check_Overriding
           (Op_Sem.Associated_Symbol, Op,
            Op_Sem.Associated_Symbol.Enclosing_Region);
      end if;

      if Op.Is_Abstract or else Op.Is_Generic_Formal or else Op.Is_Formal
        or else Not_Null (Op.Op_Equiv)
        or else Op_Sem.Associated_Symbol = null
        or else Is_Type_Region (Op_Sem.Associated_Symbol.Enclosing_Region)
        --  A copy, which does not tell whether this is a renaming
        or else Is_Hidden (Sym_Name (Op_Sem.Associated_Symbol))
        or else Op.Operation_Kind not in Operation.Operation_Specifier
      then
         return;
      end if;

      if Lists.Length (Op.Operation_Outputs) = 1 then
         Result_Mark := Lists.Nth_Element (Op.Operation_Outputs, 1);
         if Tree_Ptr_Of (Result_Mark).all in Param_Decl.Tree then
            Result_Mark := Strict_Ada.Param_Type (Result_Mark);
         end if;
         if Is_Abstract (Result_Mark, From)
           or else (Not_Null (Result_Mark)
                    and then Is_Abstract (Designated_Mark (Result_Mark), From))
         then
            Sem_Error
              (Op.Name, "Function " & Sym_Name (Op_Sem.Associated_Symbol)
               & " must be abstract, since its result type is"
               & (if Is_Abstract (Result_Mark, From) then ""
                  else " an access type for an abstract type"));
            return;
         end if;
      end if;

      if Op_Sem.Context not in Any_Interface_Item_Contexts
        and then not Globals.Is_Local_Package_Region (From)
      then
         --  Not in the declaration of a package
         return;
      elsif Lists.Is_Empty (Op.Operation_Outputs) and then Op.Is_Def then
         --  A null procedure
         return;
      end if;
      for I in 1 .. Lists.Length (Op.Operation_Inputs) loop
         exit when Its_Interface /= null;
         Its_Interface :=
           Interface_Of (Lists.Nth_Element (Op.Operation_Inputs, I));
      end loop;
      for I in 1 .. Lists.Length (Op.Operation_Outputs) loop
         exit when Its_Interface /= null;
         Its_Interface :=
           Interface_Of (Lists.Nth_Element (Op.Operation_Outputs, I));
      end loop;
      if Its_Interface /= null then
         Sem_Error
           (Op.Name, Sym_Name (Op_Sem.Associated_Symbol) & " must be abstract"
            & (if Lists.Is_Empty (Op.Operation_Outputs)
               then " or a null procedure" else "")
            & ", since it is a primitive subprogram of interface "
            & Sym_Name (Its_Interface));
      end if;
   end Check_Operation;

   function Are_Matching_Subtypes
     (Left : Optional_Tree; Left_From : Region_Ptr;
      Right : Optional_Tree; Right_From : Region_Ptr) return Boolean is
     (Compare_Types
        (Left, Left_From, Right, Right_From, null, null) in
           Not_Known | Subtype_Conformant);

   procedure Check_Type
     (T : Type_Decl.Tree; From : Region_Ptr; Is_Limited : Boolean) is
      Unit : Optional_Tree := Formal_Module (T.Formal);
      Is_Ok : Boolean;
      Sym  : Sym_Ptr;
   begin
      if Actual_Types.Is_Checked_Before (T) then
         return;
      end if;
      Actual_Types.Check_Name (T, From, Is_Ok);
      if not Is_Ok then
         return;
      end if;
      if Not_Null (T.Formal)
        and then
          (Is_Null (Unit)
           or else not Module.Tree (Tree_Ptr_Of (Unit).all).Is_Abstract)
        and then Is_Abstract (T.Type_Definition, From)
      then
         Sem_Error
           (T.Type_Definition, Actual_Types.What (T) & " cannot be abstract, since the formal "
            & "type is not");
      elsif Not_Null (Unit) then
         Check_Actual (Module.Tree (Tree_Ptr_Of (Unit).all), T, From, Is_Ok);
         if Is_Ok then
            Actual_Types.Check_Match (T, From, Is_Limited);
         end if;
         return;
      elsif Not_Null (T.Formal) then
         Actual_Types.Check_Match (T, From, Is_Limited);
      elsif not T.Is_New_Type then
         if Is_Component_Of_Array (T.Name) then
            Check_Not_Abstract
              (T.Type_Definition, From, "The type of a component");
         end if;
         return;
      end if;
      Sym := Strict_Ada.Type_Symbol (T.Name, From);
      Unit := Strict_Ada.Module_Of (Sym);
      if Is_Null (Unit)
        or else Module.Tree (Tree_Ptr_Of (Unit).all).Category = Other_Type
      then
         return;
      end if;
      Check_Derivation (Module.Tree (Tree_Ptr_Of (Unit).all), From);
      if Module.Tree (Tree_Ptr_Of (Unit).all).Category in
        Task_Type | Protected_Type
      then
         Check_Unit (Sym, From);
      end if;
      if Module.Tree (Tree_Ptr_Of (Unit).all).Category in
        Extension | Limited_Extension | Task_Type | Protected_Type
        and then not Module.Tree (Tree_Ptr_Of (Unit).all).Is_Abstract
        and then
          (Category_Of (Sym) in Task_Type | Protected_Type
           or else not Is_Hidden (Sym_Name (Sym)))
      then
         Check_All_Overridden (T, Sym, From);
      end if;
      if Not_Null (T.Partial_View) then
         declare
            Partial : constant Optional_Tree := Module_In (T.Partial_View);
         begin
            if Not_Null (Partial)
              and then Module.Tree (Tree_Ptr_Of (Partial).all).Is_Tagged
            then
               Check_Derivation
                 (Module.Tree (Tree_Ptr_Of (Partial).all), From);
               Check_Views
                 (Module.Tree (Tree_Ptr_Of (Partial).all),
                  Module.Tree (Tree_Ptr_Of (Unit).all), Sym, From);
            end if;
         end;
      end if;
   end Check_Type;

   -------------- Targets of requeue and select statements --------------

   function Same_Params
     (Target : Operation.Tree; Its_Region : Region_Ptr; First : Positive;
      Op : Operation.Tree; From : Region_Ptr) return Boolean is
   --  Return True if the parameters of Target from the one with the number
   --  First agree with those of Op.  Parameters that the parser has added have
   --  names with "@".
      Left, Right : Lists.List;

      procedure Add (Inputs : Lists.List; First : Positive;
                     To : in out Lists.List) is
      begin
         for I in First .. Lists.Length (Inputs) loop
            if not Is_Hidden (Subtree_Image (Param_Decl.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Inputs, I)).all).Name))
            then
               Lists.Append (To, Lists.Nth_Element (Inputs, I));
            end if;
         end loop;
      end Add;
   begin
      Add (Target.Operation_Inputs, First, Left);
      Add (Op.Operation_Inputs, 1, Right);
      if Lists.Is_Empty (Left) then
         return True;
      elsif Lists.Length (Left) /= Lists.Length (Right) then
         return False;
      end if;
      return
        (for all I in 1 .. Lists.Length (Left) =>
           Mode_Of (Lists.Nth_Element (Left, I)) =
             Mode_Of (Lists.Nth_Element (Right, I))
           and then Compare_Types
             (Strict_Ada.Param_Type (Lists.Nth_Element (Left, I)), Its_Region,
              Strict_Ada.Param_Type (Lists.Nth_Element (Right, I)), From,
              Ancestor => null, Its_Type => null)
                in Not_Known | Subtype_Conformant);
   end Same_Params;

   function Is_Constant_View
     (Name : Optional_Tree; From : Region_Ptr) return Boolean is
   --  Return True if it is certain that the object Name, or what it
   --  designates if it is an access value, cannot be updated
      T   : Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
      Its_Type : constant Sym_Ptr := Strict_Ada.Extended_Type (Name, From);
      Sym : Sym_Ptr;

      function Is_Access_To_Constant (Sym : Sym_Ptr) return Boolean is
        (Sym /= null
         and then Not_Null (Sym.Definition)
         and then Tree_Ptr_Of (Sym.Definition).all in Type_Decl.Tree
         and then Ada.Strings.Fixed.Index
           (Subtree_Image (Type_Decl.Tree
              (Tree_Ptr_Of (Sym.Definition).all).Type_Definition),
            "Access_Constant") > 0);
   begin
      if Strict_Ada.Designated_Type (Its_Type) /= null then
         return Is_Access_To_Constant (Strict_Ada.Declared_Type (Its_Type));
      elsif T in Identifier.Tree then
         Sym := Lookup_In_Region_Chain (From, Identifier.Tree (T).Str);
      elsif T in Selection.Tree then
         if Strict_Ada.Extended_Type (Selection.Tree (T).Prefix, From) /= null
         then
            return Is_Constant_View (Selection.Tree (T).Prefix, From);
         end if;
         Sym := Strict_Ada.Name_Symbol (Name, From);
      elsif T in Invocation.Tree
        and then Not_Null (Invocation.Tree (T).Prefix)
      then
         if Invocation.Tree (T).Kind in Invocation.Class_Aggregate then
            return True;  --  A qualified expression
         elsif Subtree_Image (Invocation.Tree (T).Prefix) = """deref""" then
            return Is_Constant_View
              (Lists.Nth_Element (Invocation.Tree (T).Operands, 1), From);
         end if;
         Sym := Strict_Ada.Name_Symbol (Invocation.Tree (T).Prefix, From);
         return
           (if Sym /= null and then Sym.Kind = Type_Sym_Kind
            then Lists.Length (Invocation.Tree (T).Operands) = 1
              and then Is_Constant_View
                (Lists.Nth_Element (Invocation.Tree (T).Operands, 1), From)
            elsif Sym /= null and then Is_Operation (Sym) then True
            else Strict_Ada.Extended_Type
              (Invocation.Tree (T).Prefix, From) /= null
              and then Is_Constant_View (Invocation.Tree (T).Prefix, From));
      end if;
      return Sym /= null and then Not_Null (Sym.Definition)
        and then
          (if Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
           then Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Is_Const
             and then not Obj_Decl.Tree
               (Tree_Ptr_Of (Sym.Definition).all).Is_Ref
           elsif Tree_Ptr_Of (Sym.Definition).all in Param_Decl.Tree
           then Mode_Of (Sym.Definition) = Mode_In
           elsif Is_Operation (Sym)
           then not Lists.Is_Empty
             (Operation.Tree (Op_Of (Sym).all).Operation_Outputs)
           else False);
   end Is_Constant_View;

   function Enclosing_Operation (From : Region_Ptr) return Sym_Ptr is
   --  Return the innermost operation around From, or null
      Region : Region_Ptr := From;
   begin
      while Region /= null loop
         if Region.Associated_Symbol /= null
           and then Is_Operation (Region.Associated_Symbol)
         then
            return Region.Associated_Symbol;
         end if;
         Region := Region.Enclosing_Region;
      end loop;
      return null;
   end Enclosing_Operation;

   function Primitive_In_Lower_Case
     (Its_Type : Sym_Ptr; Lower_Name : String) return Sym_Ptr is
   --  Return a primitive subprogram of Its_Type or of one of its ancestors
      Result : Sym_Ptr;
      Ignored : Boolean;

      procedure Look_At (Old, Ancestor : Sym_Ptr) is
         pragma Unreferenced (Ancestor);
      begin
         if Result = null then
            Result := Old;
         end if;
      end Look_At;
   begin
      if Its_Type.Enclosing_Region = null then
         return null;
      end if;
      Result := Lookup_In_Region
        (Its_Type.Enclosing_Region,
         Name_In (Its_Type.Enclosing_Region, Lower_Name));
      while Result /= null and then not Is_Primitive (Result, Its_Type) loop
         Result := Next_Homonym_In_Region (Result);
      end loop;
      if Result = null then
         Visit_Inherited (Its_Type, Lower_Name, Look_At'Access, Ignored);
      end if;
      return Result;
   end Primitive_In_Lower_Case;

   procedure Check_Requeue (Call : Invocation.Tree; From : Region_Ptr) is
      Mark : constant String := "Requeue@";
      Target, Ancestor : Sym_Ptr;
      First : Positive := 1;
      Encl  : constant Sym_Ptr := Enclosing_Operation (From);
   begin
      if Is_Null (Call.Prefix) then
         return;
      elsif Tree_Ptr_Of (Call.Prefix).all in Selection.Tree then
         declare
            Sel : Selection.Tree renames
              Selection.Tree (Tree_Ptr_Of (Call.Prefix).all);
            Str : constant String := Subtree_Image (Sel.Selector);
            Object : Optional_Tree;
            Its_Type : Sym_Ptr;
         begin
            if Ada.Strings.Fixed.Head (Str, Mark'Length) /= Mark then
               return;
            end if;
            Object := Strict_Ada.Unresolved_Copy (Sel.Prefix);
            Its_Type := Strict_Ada.Object_Or_Designated_Type (Object, From);
            if Its_Type = null then
               return;
            end if;
            Target := Strict_Ada.Concurrent_Entity
              (Its_Type, "Op@" & Str (Str'First + Mark'Length .. Str'Last),
               Ancestor);
            if Target = null then
               First := 2;
               Target := Primitive_In_Lower_Case
                 (Its_Type, Str (Str'First + Mark'Length .. Str'Last));
            end if;
            if Target /= null
              and then
                (if First = 1
                 then Category_Of (Its_Type) = Protected_Type
                 else not Lists.Is_Empty (Operation.Tree
                     (Op_Of (Target).all).Operation_Inputs)
                   and then Mode_Of (Lists.Nth_Element (Operation.Tree
                     (Op_Of (Target).all).Operation_Inputs, 1)) /= Mode_In)
              and then Is_Constant_View (Object, From)
            then
               Sem_Error
                 (Sel.Prefix, "the target of a requeue statement must be an "
                  & "entry of a variable, not of a constant");
               return;
            end if;
         end;
      elsif Tree_Ptr_Of (Call.Prefix).all in Identifier.Tree then
         declare
            Str : constant String := Subtree_Image (Call.Prefix);
            Place : constant Natural :=
              Ada.Strings.Fixed.Index (Str, "@" & Mark);
         begin
            if Place = 0 or else Lists.Is_Empty (Call.Operands)
              or else not Is_Hidden
                (Subtree_Image (Lists.Nth_Element (Call.Operands, 1)))
            then
               --  An entry of the same unit has Self@ here.  Otherwise this
               --  is a call that Concurrent_Call has made of X.P.
               return;
            end if;
            Target := Strict_Ada.Name_Symbol
              (Identifier.Make
                 (Str (Str'First .. Place) & "Op@"
                  & Str (Place + 1 + Mark'Length .. Str'Last),
                  Call.Source_Pos), From);
         end;
      end if;
      if Target = null then
         return;
      end if;

      if Encl = null
        or else
          (Ada.Strings.Fixed.Index (Sym_Name (Encl), "@Body@") = 0
           and then Ada.Strings.Fixed.Index (Sym_Name (Encl), "Accept@") = 0)
      then
         return;
      end if;
      Ancestor := Target;
      while Ancestor /= null loop
         if not Is_Operation (Ancestor)
           or else Same_Params
             (Operation.Tree (Op_Of (Ancestor).all),
              Ancestor.Enclosing_Region, First,
              Operation.Tree (Op_Of (Encl).all), Encl.Enclosing_Region)
         then
            return;
         end if;
         Ancestor := Next_Homonym_In_Region (Ancestor);
      end loop;
      Sem_Error
        (Call, "the target of a requeue statement must have no parameters, or "
         & "the same modes and subtypes of parameters as the enclosing "
         & "entry body or accept statement");
   end Check_Requeue;

   procedure Check_Select_Target
     (Call : Invocation.Tree; From : Region_Ptr) is
      Name : constant Optional_Tree := Call.Prefix;
      Op, Ancestor : Sym_Ptr;

      function Is_Declared (Sym : Sym_Ptr) return Boolean is
      --  Return True for a subprogram that is not a renaming
        (Is_Operation (Sym)
         and then not Operation.Tree (Op_Of (Sym).all).Is_Entry
         and then Is_Null (Operation.Tree (Op_Of (Sym).all).Op_Equiv)
         and then not Operation.Tree (Op_Of (Sym).all).Is_Renaming_As_Body
         and then not Operation.Tree (Op_Of (Sym).all).Is_Formal
         and then not Operation.Tree (Op_Of (Sym).all).Is_Generic_Formal
         and then Lists.Is_Empty
           (Operation.Tree (Op_Of (Sym).all).Operation_Outputs));

      function Plain (Str : String) return String is
      --  Return the name in the source for P or P@Access
        (if Ada.Strings.Fixed.Index (Str, "@") <= Str'First then Str
         else Str
           (Str'First .. Ada.Strings.Fixed.Index (Str, "@") - 1));
   begin
      if Is_Null (Name) or else Tree_Ptr_Of (Name).all in Invocation.Tree then
         return;
      end if;
      if Tree_Ptr_Of (Name).all in Selection.Tree
        and then Strict_Ada.Object_Or_Designated_Type
          (Selection.Tree (Tree_Ptr_Of (Name).all).Prefix, From) /= null
      then
         declare
            Sel : Selection.Tree renames
              Selection.Tree (Tree_Ptr_Of (Name).all);
            Its_Type : constant Sym_Ptr :=
              Strict_Ada.Object_Or_Designated_Type (Sel.Prefix, From);
            Str : constant String := Plain (Subtree_Image (Sel.Selector));
         begin
            Op := Strict_Ada.Concurrent_Entity
              (Its_Type, "Op@" & Lower (Str), Ancestor);
            if Op = null then
               Op := Strict_Ada.Primitive_Named
                 (Str, Its_Type, 1, Lists.Length (Call.Operands) + 1);
            end if;
         end;
      else
         Op := Strict_Ada.Name_Symbol (Name, From);
      end if;
      if Op = null then
         return;
      end if;
      Ancestor := Op;
      while Ancestor /= null loop
         if not Is_Declared (Ancestor) then
            return;
         end if;
         Ancestor := Next_Homonym_In_Region (Ancestor);
      end loop;
      Sem_Error
        (Call, "a call of an entry is expected here, or a call of a primitive "
         & "procedure of a limited interface that has the interface as its "
         & "first parameter");
   end Check_Select_Target;

   procedure Check_Trigger (Call : Invocation.Tree; From : Region_Ptr) is
      Encl : constant Sym_Ptr := Enclosing_Operation (From);
      Is_Renamed : Boolean := False;
      Name, Copy : Optional_Tree;
   begin
      if Encl = null or else Sym_Name (Encl) /= "Trigger@"
        or else Is_Null (Call.Prefix)
      then
         return;
      end if;
      Name :=
        (if Tree_Ptr_Of (Call.Prefix).all in Selection.Tree
         then Selection.Tree (Tree_Ptr_Of (Call.Prefix).all).Selector
         else Call.Prefix);
      if Tree_Ptr_Of (Name).all not in Identifier.Tree
        or else (for some C of Subtree_Image (Name) => C in '@' | '"')
      then
         return;
      end if;
      Copy := Strict_Ada.Unresolved_Copy (Invocation.Make
        (Kind => Invocation.Operation_Call,
         Prefix => Call.Prefix,
         Operands => Call.Operands,
         Source_Pos => Call.Source_Pos));
      Lists.Append
        (Invocation.Tree (Tree_Ptr_Of (Copy).all).Operands,
         Reference.Make
           (Key => Identifier.Make ("Wait@", Call.Source_Pos),
            Referent => Identifier.Make ("0.0", Call.Source_Pos)));
      Strict_Ada.Resolve_Timed_Call
        (Invocation.Tree (Tree_Ptr_Of (Copy).all), From, Is_Renamed);
      if Is_Renamed then
         Check_Select_Target
           (Invocation.Tree (Tree_Ptr_Of (Copy).all), From);
      end if;
   end Check_Trigger;

end PSC.Trees.Semantics.Interface_Rules;
