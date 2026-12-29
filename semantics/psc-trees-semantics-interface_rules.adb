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

with PSC.Source_Positions;
with PSC.Trees.Identifier;
with PSC.Trees.Invocation;
with PSC.Trees.Lists;
with PSC.Trees.Module;
with PSC.Trees.Operation;
with PSC.Trees.Param_Decl;
with PSC.Trees.Qualified_Name;
with PSC.Trees.Qualifier;
with PSC.Trees.Semantics.Globals;
with PSC.Trees.Semantics.Instances;
with PSC.Trees.Semantics.Strict_Ada;
package body PSC.Trees.Semantics.Interface_Rules is

   use Symbols;
   use Module;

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
   --  Return True for a type that is limited, and not only since a component
   --  is.  Limitedness is not inherited from an interface.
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
     (Formal : Module.Tree; T : Type_Decl.Tree; From : Region_Ptr) is
   --  T gives the actual type for a formal type of a generic unit
      Actual : constant Sym_Ptr := Type_Named (T.Type_Definition, From);
      Kind : Kind_Of_Type;
      Category : Category_Enum;
      Actual_Interfaces : Sym_Vectors.Vector;
   begin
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
         Sem_Error
           (T.Type_Definition, "the actual type for " & Name_Of (Formal)
            & " must be " & Image (Formal.Category));
         return;
      elsif Formal.Category = Synchronized_Private_Extension
        and then not Is_Synchronized_Tagged (Actual)
      then
         Sem_Error
           (T.Type_Definition, "the actual type for " & Name_Of (Formal)
            & " must be a synchronized tagged type");
         return;
      end if;
      Add_Interfaces (Actual, Actual_Interfaces);
      for Item of Interfaces_Of (Formal, From) loop
         if not Actual_Interfaces.Contains (Item) then
            Sem_Error
              (T.Type_Definition, "the actual type for " & Name_Of (Formal)
               & " must be derived from interface " & Sym_Name (Item));
            return;
         end if;
      end loop;
   end Check_Actual;

   function Is_Component_Of_Array (Name : Optional_Tree) return Boolean is
   --  Return True for the subtype T@Comp; see Declare_Array in ada_strict.y
      Image  : constant String := Subtree_Image (Name);
      Suffix : constant String := "@Comp";
   begin
      return Image'Length > Suffix'Length
        and then Image (Image'Last - Suffix'Length + 1 .. Image'Last) = Suffix;
   end Is_Component_Of_Array;

   function Is_Hidden (Name : String) return Boolean is
     (for some C of Name => C in '@' | '$' | '#');
   --  Return True for an entity that the parser has added

   function Is_Class_Wide (Mark : Optional_Tree) return Boolean is
     (Tree_Ptr_Of (Mark).all in Qualifier.Tree
      and then Qualifier.Tree (Tree_Ptr_Of (Mark).all).Qualifiers
        (Qualifier.Is_Polymorphic));

   function Is_Abstract (Mark : Optional_Tree; From : Region_Ptr)
     return Boolean is
     (Not_Null (Mark) and then not Is_Class_Wide (Mark)
      and then Type_Named (Mark, From) /= null
      and then Category_Of (Type_Named (Mark, From)) /= Other_Type
      and then Strict_Ada.Is_Abstract_Type (Type_Named (Mark, From)));

   function Designated_Mark (Mark : Optional_Tree) return Optional_Tree is
   --  If Mark is the tree for an access definition, then return the name of
   --  the designated subtype, else null.  See Access_To in ada_strict.y.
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

   procedure Check_Not_Abstract
     (Mark : Optional_Tree; From : Symbols.Region_Ptr; What : String) is
   begin
      if Is_Abstract (Mark, From) then
         Sem_Error
           (Mark, What & " cannot be the abstract type "
            & Sym_Name (Type_Named (Mark, From)));
      end if;
   end Check_Not_Abstract;

   procedure Check_Object (Obj : Obj_Decl.Tree; From : Symbols.Region_Ptr) is
   begin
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
      if Op.Is_Abstract or else Op.Is_Generic_Formal or else Op.Is_Formal
        or else Op_Sem.Associated_Symbol = null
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

   procedure Check_Type (T : Type_Decl.Tree; From : Region_Ptr) is
      Unit : Optional_Tree := Formal_Module (T.Formal);
      Sym  : Sym_Ptr;
   begin
      if Not_Null (T.Formal)
        and then
          (Is_Null (Unit)
           or else not Module.Tree (Tree_Ptr_Of (Unit).all).Is_Abstract)
        and then Is_Abstract (T.Type_Definition, From)
      then
         Sem_Error
           (T.Type_Definition, "the actual type for "
            & Subtree_Image (T.Name) & " cannot be abstract, since the formal "
            & "type is not");
      elsif Not_Null (Unit) then
         Check_Actual (Module.Tree (Tree_Ptr_Of (Unit).all), T, From);
         return;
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

end PSC.Trees.Semantics.Interface_Rules;
