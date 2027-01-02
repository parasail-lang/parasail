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
with Ada.Containers.Indefinite_Hashed_Maps;
with Ada.Containers.Indefinite_Hashed_Sets;
with Ada.Strings.Fixed;
with Ada.Strings.Hash;
with PSC.Source_Positions;
with PSC.Strings;
with PSC.Trees.Identifier;
with PSC.Trees.Invocation;
with PSC.Trees.Iterator;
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
with PSC.Trees.Semantics.Globals;
with PSC.Trees.Semantics.Instances;
with PSC.Trees.Semantics.Strict_Ada;
with PSC.Trees.Type_Decl;
package body PSC.Trees.Semantics.Access_Rules is

   use PSC.Symbols;

   package Key_Sets is new Ada.Containers.Indefinite_Hashed_Sets
     (String, Ada.Strings.Hash, "=");

   Prefixes : Key_Sets.Set;
   --  The places of the prefixes that Note_Access got
   Attributes : Key_Sets.Set;
   --  Those that Note_Attribute got
   Unrestricted : Key_Sets.Set;
   --  Those that Note_Unrestricted_Access got
   Reported : Key_Sets.Set;
   --  Where there was something to report.  An expression can be resolved more
   --  than once.

   function Lower (Str : String) return String
     renames Ada.Characters.Handling.To_Lower;

   function Key (OT : Optional_Tree) return String is
      Pos : constant Source_Positions.Source_Position := Find_Source_Pos (OT);
   begin
      return Pos.File'Image & Pos.Line'Image & Pos.Col'Image;
   end Key;

   procedure Report (Where : Optional_Tree; Message : String) is
   begin
      if not Reported.Contains (Key (Where)) then
         Reported.Insert (Key (Where));
         Sem_Error (Where, Message);
      end if;
   end Report;

   procedure Note_Unrestricted_Access (Prefix : Optional_Tree) is
   begin
      Unrestricted.Include (Key (Prefix));
   end Note_Unrestricted_Access;

   procedure Note_Access (Prefix : Optional_Tree) is
   begin
      if not Unrestricted.Contains (Key (Prefix)) then
         Prefixes.Include (Key (Prefix));
      end if;
   end Note_Access;

   function Is_Access (Prefix : Optional_Tree) return Boolean is
     (not Prefixes.Is_Empty and then Prefixes.Contains (Key (Prefix)));

   type Protected_Info is record
      Level : Natural;     --  That of the protected object
      Op    : Operation.Tree;  --  The subprogram, without the object
      From  : Region_Ptr;  --  Where it is declared
      Name  : Optional_Tree;  --  The prefix of 'Access
   end record;

   package Protected_Maps is new Ada.Containers.Indefinite_Hashed_Maps
     (String, Protected_Info, Ada.Strings.Hash, "=");

   Protected_Values : Protected_Maps.Map;
   --  The values O.P'Access, by position

   -------------------------- Profiles --------------------------

   type Profile is record
      Op   : Tree_Ptr := null;
      From : Region_Ptr := null;
   end record;
   --  Op is an Operation.Tree, or null if the profile is not known.  From is
   --  where its names are to be looked up.

   function Profile_Of (Op_Sem : Operation_Sem_Ptr) return Profile is
     (if Op_Sem = null or else Is_Null (Op_Sem.Definition)
        or else Tree_Ptr_Of (Op_Sem.Definition).all not in Operation.Tree
        or else Op_Sem.Nested_Region = null
      then (null, null)
      else (Tree_Ptr_Of (Op_Sem.Definition), Op_Sem.Nested_Region));

   function Profile_Of (T : Type_Sem_Ptr) return Profile is
     (if T = null then (null, null) else Profile_Of (T.Func_Type_Op_Sem));

   function Conform (Left, Right : Profile) return Boolean is
     (Left.Op = null or else Right.Op = null
      or else Actual_Types.Are_Subtype_Conformant
        (Operation.Tree (Left.Op.all), Left.From,
         Operation.Tree (Right.Op.all), Right.From));

   function Is_Protected (P : Profile) return Boolean is
     (P.Op /= null
      and then Operation.Tree (P.Op.all).Operation_Kind in
        Operation.Protected_Func_Type | Operation.Protected_Proc_Type);

   function Is_Anonymous (T : Type_Sem_Ptr) return Boolean;

   function Type_Name (T : Type_Sem_Ptr) return String is
     (if Is_Anonymous (T) or else T.Associated_Symbol = null
        or else (for some C of Sym_Name (T.Associated_Symbol) => C = '@')
      then "the expected type"
      else "type " & Sym_Name (T.Associated_Symbol));

   function Is_Anonymous (T : Type_Sem_Ptr) return Boolean is
     (T.New_Type_Counter = Anonymous_Type_Indicator);

   ------------------------ Accessibility ------------------------

   function Level_Of (Region : Region_Ptr) return Natural is
   --  Return the number of masters that enclose what is declared in Region:
   --  bodies, other than those of packages, and blocks
      Next : Region_Ptr := Region;
      Result : Natural := 0;
   begin
      while Next /= null loop
         if Next.Kind = Operation_Body_Region_Kind
           or else
             (Next.Kind = Block_Stmt_Region_Kind
              and then not Globals.Is_Local_Package_Region (Next))
         then
            Result := Result + 1;
         end if;
         Next := Next.Enclosing_Region;
      end loop;
      return Result;
   end Level_Of;

   function Level_Of (Sym : Sym_Ptr) return Natural is
     (if Sym = null then 0 else Level_Of (Sym.Enclosing_Region));

   function Ancestor (T : Type_Sem_Ptr) return Sym_Ptr is
   --  Return the symbol of the type from which T is derived, directly or not
      Result : Sym_Ptr := T.Associated_Symbol;
      Next : Sym_Ptr;
   begin
      for I in 1 .. 100 loop
         exit when Result = null;
         Next := Strict_Ada.Parent (Result);
         exit when Next = null;
         Result := Next;
      end loop;
      return Result;
   end Ancestor;

   function Is_Result (T : Type_Sem_Ptr; Func : Sym_Ptr) return Boolean is
   --  Return True if the anonymous type T is that of the result of Func
   begin
      if Func = null or else Is_Null (Func.Definition)
        or else Tree_Ptr_Of (Func.Definition).all not in Operation.Tree
        or else Is_Null (T.Func_Type_Op_Sem.Definition)
      then
         return False;
      end if;
      declare
         Outputs : Lists.List renames Operation.Tree
           (Tree_Ptr_Of (Func.Definition).all).Operation_Outputs;
         use type Source_Positions.Source_Position;
      begin
         return
           (for some I in 1 .. Lists.Length (Outputs) =>
              Find_Source_Pos (Lists.Nth_Element (Outputs, I)) =
                Find_Source_Pos (T.Func_Type_Op_Sem.Definition));
      end;
   end Is_Result;

   function Level_Of_Access (T : Type_Sem_Ptr) return Natural is
   --  Return the level of an access type.  That of a parameter is deeper than
   --  any other, RM 3.10.2 (13.1/2).
      Region : Region_Ptr;
   begin
      if not Is_Anonymous (T) then
         return Level_Of (Ancestor (T));
      end if;
      Region :=
        (if T.Func_Type_Op_Sem.Nested_Region = null then null
         else T.Func_Type_Op_Sem.Nested_Region.Enclosing_Region);
      return
        (if Region = null then 0
         elsif Region.Kind /= Operation_Param_Region_Kind
         then Level_Of (Region)
         elsif Is_Result (T, Region.Associated_Symbol)
         then Level_Of (Region)
         else Natural'Last);
   end Level_Of_Access;

   function Level_Of (Its_Module : Module_Sem_Ptr) return Natural is
     (if Its_Module = null then 0
      else Level_Of (Its_Module.Associated_Symbol));

   function Level_Of_First (Its_Type : Type_Sem_Ptr) return Natural is
     (if Its_Type = null or else Its_Type.Associated_Symbol = null then 0
      else Level_Of (Ancestor (Its_Type)));

   function Renamed (Op_Sem : Operation_Sem_Ptr) return Operation_Sem_Ptr is
   --  Return the subprogram that Op_Sem renames, or Op_Sem itself.  A view
   --  has the level of the entity.
     (if Op_Sem.Equiv_To = null then Op_Sem else Follow_Op_Equiv (Op_Sem));

   function Level_Of_Object (Name : Optional_Tree; From : Region_Ptr)
     return Natural is
   --  Return the level of an object, or 0 if it is not known
      Sym : Sym_Ptr;
   begin
      if Is_Null (Name) then
         return 0;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
      begin
         if T in Identifier.Tree | Selection.Tree then
            Sym := Strict_Ada.Name_Symbol (Name, From);
            if Sym /= null
              and then Sym.Kind in Object_Sym_Kind | Param_Sym_Kind
              and then Strict_Ada.Symbol_Type (Sym) /= null
              and then Strict_Ada.Designated_Type
                (Strict_Ada.Symbol_Type (Sym)) /= null
            then
               --  X.all has the level of the type of X
               return Level_Of (Strict_Ada.Symbol_Type (Sym));
            elsif Sym /= null then
               return Level_Of (Sym.Enclosing_Region)
                 + (if Sym.Enclosing_Region.Kind = Operation_Param_Region_Kind
                    then 1 else 0);
            elsif T in Selection.Tree then
               return Level_Of_Object (Selection.Tree (T).Prefix, From);
            end if;
         elsif T in Invocation.Tree
           and then Invocation."=" (Invocation.Tree (T).Kind,
                                    Invocation.Container_Indexing)
         then
            return Level_Of_Object (Invocation.Tree (T).Prefix, From);
         end if;
         return 0;
      end;
   end Level_Of_Object;

   procedure Note_Attribute (Prefix : Optional_Tree) is
   begin
      Attributes.Include (Key (Prefix));
   end Note_Attribute;

   function Has_Aliased_Components (Sym : Sym_Ptr) return Boolean is
   --  Return True if array type Sym has aliased components
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. 100 loop
         exit when Next = null
           or else not Is_Strict_Ada_Region (Next.Enclosing_Region);
         if Not_Null (Next.Definition)
           and then Tree_Ptr_Of (Next.Definition).all in Type_Decl.Tree
         then
            declare
               Def : constant Optional_Tree := Type_Decl.Tree
                 (Tree_Ptr_Of (Next.Definition).all).Type_Definition;
            begin
               if Not_Null (Def)
                 and then Tree_Ptr_Of (Def).all in Qualified_Name.Tree
                 and then Qualified_Name.Tree (Tree_Ptr_Of (Def).all)
                   .Is_Aliased
               then
                  return True;
               end if;
            end;
         end if;
         Next := Strict_Ada.Parent (Next);
      end loop;
      return False;
   end Has_Aliased_Components;

   function Is_Aliased_View
     (Name : Optional_Tree; From : Region_Ptr; Depth : Natural := 0)
      return Boolean;
   --  Return False if Name denotes a view of an object that is not aliased.
   --  Return True if that is not known.

   function Is_Aliased_Object (Sym : Sym_Ptr; Depth : Natural)
     return Boolean is
   --  Is_Aliased_View for an object, a component, or a parameter

      function Is_Tagged return Boolean is
         Its_Type : constant Sym_Ptr := Strict_Ada.Symbol_Type (Sym);
      begin
         return Its_Type = null or else Strict_Ada.Is_Tagged (Its_Type)
           or else Strict_Ada.Is_Class_Wide_Subtype (Its_Type);
      end Is_Tagged;
   begin
      if Is_Null (Sym.Definition) then
         return True;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (Sym.Definition).all;
      begin
         if T in Obj_Decl.Tree then
            declare
               Decl : Obj_Decl.Tree renames Obj_Decl.Tree (T);
            begin
               if Decl.Is_Aliased or else Decl.Is_Renamed_Value then
                  return True;
               elsif Decl.Is_Ref then
                  return
                    ((T.Is_Formal_Param or else Decl.Is_Generic_Formal)
                     and then Is_Tagged)
                    or else Is_Aliased_View
                      (Decl.Obj_Value, Sym.Enclosing_Region, Depth + 1);
               end if;
               return (T.Is_Formal_Param or else Decl.Is_Generic_Formal)
                 and then Is_Tagged;
            end;
         elsif T in Param_Decl.Tree then
            return Param_Decl.Tree (T).Kind in Param_Decl.Ref_Param_Kinds
              or else Is_Tagged;
         elsif T in Iterator.Tree then
            declare
               Iter : Iterator.Tree renames Iterator.Tree (T);
               use type Iterator.Iterator_Kind_Enum;
               Of_Type : constant Sym_Ptr :=
                 (if Iter.Kind /= Iterator.Each_Value then null
                  else Strict_Ada.Subtype_Of
                    (Iter.Obj_Value, Sym.Enclosing_Region));
            begin
               if Iter.Kind = Iterator.Set_Iterator then
                  return False;  --  A loop parameter
               end if;
               return Of_Type = null or else not Strict_Ada.Is_Array (Of_Type)
                 or else Has_Aliased_Components (Of_Type);
            end;
         end if;
         return True;
      end;
   end Is_Aliased_Object;

   function Is_Aliased_View
     (Name : Optional_Tree; From : Region_Ptr; Depth : Natural := 0)
      return Boolean is

      function Component_Of (Prefix, Selector : Optional_Tree)
        return Sym_Ptr is
         Of_Type : Sym_Ptr := Strict_Ada.Subtype_Of (Prefix, From);
      begin
         if Of_Type /= null
           and then Strict_Ada.Designated_Type (Of_Type) /= null
         then
            Of_Type := Strict_Ada.Designated_Type (Of_Type);
         end if;
         return
           (if Of_Type = null then null
            else Strict_Ada.Component (Of_Type, Selector));
      end Component_Of;

      Sym : Sym_Ptr;
   begin
      if Is_Null (Name) or else Depth > 20 then
         return True;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
      begin
         if T in Identifier.Tree | Selection.Tree | Qualified_Name.Tree then
            Sym := Strict_Ada.Name_Symbol (Name, From);
            if Sym = null and then T in Selection.Tree then
               Sym := Component_Of
                 (Selection.Tree (T).Prefix, Selection.Tree (T).Selector);
            elsif Sym = null and then T in Qualified_Name.Tree then
               Sym := Component_Of
                 (Qualified_Name.Tree (T).Prefix, Qualified_Name.Tree (T).Id);
            end if;
            return Sym = null
              or else Sym.Kind not in Param_Sym_Kind .. Component_Sym_Kind
              or else Is_Aliased_Object (Sym, Depth);
         elsif T in Invocation.Tree
           and then Lists.Length (Invocation.Tree (T).Operands) >= 1
           and then Not_Null (Invocation.Tree (T).Prefix)
         then
            declare
               Prefix : constant Optional_Tree := Invocation.Tree (T).Prefix;
            begin
               if Tree_Ptr_Of (Prefix).all in Identifier.Tree
                 and then Strings.To_String (Identifier.Tree
                   (Tree_Ptr_Of (Prefix).all).Str) (1) = '"'
               then
                  return True;  --  A dereference, for example
               elsif Strict_Ada.Type_Symbol (Prefix, From) /= null then
                  --  A conversion
                  return Lists.Length (Invocation.Tree (T).Operands) /= 1
                    or else Is_Aliased_View
                      (Lists.Nth_Element (Invocation.Tree (T).Operands, 1),
                       From, Depth + 1);
               end if;
               Sym := Strict_Ada.Subtype_Of (Prefix, From);
               if Sym /= null
                 and then Strict_Ada.Designated_Type (Sym) /= null
               then
                  Sym := Strict_Ada.Designated_Type (Sym);
               end if;
               return Sym = null or else not Strict_Ada.Is_Array (Sym)
                 or else Has_Aliased_Components (Sym);
            end;
         end if;
         return True;
      end;
   end Is_Aliased_View;

   procedure Check_Aliased (Prefix : Optional_Tree; From : Region_Ptr) is
   begin
      if Attributes.Contains (Key (Prefix))
        and then not Is_Aliased_View (Prefix, From)
      then
         Report (Prefix, Subtree_Image (Prefix)
           & " is not aliased (RM 3.10.2 (24))");
      end if;
   end Check_Aliased;

   function Is_Checked_Object
     (Prefix : Optional_Tree; From : Region_Ptr) return Boolean is
     (Attributes.Contains (Key (Prefix))
      and then Is_Aliased_View (Prefix, From));

   procedure Note_Protected_Access
     (Value, Name : Optional_Tree; From : Symbols.Region_Ptr)
   is
      Call : constant Optional_Tree :=
        Operation.Tree (Tree_Ptr_Of (Value).all).Statements;
      Op : constant Sym_Ptr :=
        (if Is_Null (Call)
           or else Tree_Ptr_Of (Call).all not in Invocation.Tree
         then null
         else Strict_Ada.Name_Symbol
           (Invocation.Tree (Tree_Ptr_Of (Call).all).Prefix, From));
   begin
      if Tree_Ptr_Of (Name).all not in Selection.Tree or else Op = null
        or else Is_Null (Op.Definition)
        or else Tree_Ptr_Of (Op.Definition).all not in Operation.Tree
        or else Unrestricted.Contains (Key (Name))
      then
         return;
      end if;
      declare
         Without_Object : Operation.Tree :=
           Operation.Tree (Tree_Ptr_Of (Op.Definition).all);
         Inputs : Lists.List;
      begin
         for I in 2 .. Lists.Length (Without_Object.Operation_Inputs) loop
            Lists.Append
              (Inputs, Lists.Nth_Element (Without_Object.Operation_Inputs, I));
         end loop;
         Without_Object.Operation_Inputs := Inputs;
         Protected_Values.Include
           (Key (Value),
            (Level =>
               (if Ada.Strings.Fixed.Index
                  (Lower (Sym_Name (Op)), Lower (Subtree_Image
                     (Selection.Tree (Tree_Ptr_Of (Name).all).Prefix)) & "@")
                       = 1
                then Level_Of (Op)
                --  The current instance, or the only object of the type
                else Level_Of_Object
                  (Selection.Tree (Tree_Ptr_Of (Name).all).Prefix, From)),
             Op    => Without_Object,
             From  => Op.Enclosing_Region,
             Name  => Strict_Ada.Unresolved_Copy (Name)));
      end;
   end Note_Protected_Access;

   function Is_In_Instance_Body (From : Region_Ptr) return Boolean is
   --  Return True in the body of an instance of a generic unit, where the
   --  rules were checked already, RM 12.3 (11)
      Next : Region_Ptr := From;
      In_Subprogram : Boolean := False;
   begin
      while Next /= null loop
         if Next.Kind = Operation_Body_Region_Kind then
            In_Subprogram := True;
         elsif Next.Kind = Block_Stmt_Region_Kind
           and then Next.Lookup_Parent /= null
         then
            --  A package that is declared in a subprogram has only one region.
            --  The parts of its body that matter are in its subprograms.
            if In_Subprogram then
               return True;
            end if;
         elsif Next.Associated_Symbol /= null
           and then Not_Null (Next.Associated_Symbol.Definition)
           and then Tree_Ptr_Of (Next.Associated_Symbol.Definition).all in
             Module.Tree
         then
            declare
               Unit : Module.Tree renames Module.Tree
                 (Tree_Ptr_Of (Next.Associated_Symbol.Definition).all);
            begin
               if Not_Null (Unit.Instance_Of) and then not Unit.Is_Interface
                 and then not Instances.Is_Sample (Unit)
               then
                  return True;
               end if;
            end;
         end if;
         Next := Next.Enclosing_Region;
      end loop;
      return False;
   end Is_In_Instance_Body;

   ------------------------ Generic units ------------------------

   function Generic_Body (From : Region_Ptr) return Region_Ptr is
   --  If From is in the body of a generic unit, which is being analyzed
   --  itself, then return the region of the body, else null
      Next : Region_Ptr := From;
   begin
      while Next /= null loop
         if Next.Associated_Symbol /= null
           and then Not_Null (Next.Associated_Symbol.Definition)
           and then Tree_Ptr_Of (Next.Associated_Symbol.Definition).all in
             Module.Tree
           and then Instances.Is_Sample
             (Module.Tree (Tree_Ptr_Of
                (Next.Associated_Symbol.Definition).all))
         then
            return
              (if Module.Tree (Tree_Ptr_Of
                 (Next.Associated_Symbol.Definition).all).Is_Interface
               then null else Next);
         end if;
         Next := Next.Enclosing_Region;
      end loop;
      return null;
   end Generic_Body;

   function Is_In_Generic_Body (From : Region_Ptr) return Boolean is
     (Generic_Body (From) /= null);

   function Is_Within (Sym : Sym_Ptr; Unit : Region_Ptr) return Boolean is
   --  Return True if Sym is declared within the generic unit whose body has
   --  region Unit
      Next : Region_Ptr :=
        (if Sym = null then null else Sym.Enclosing_Region);
   begin
      while Next /= null loop
         if Next = Unit
           or else
             (Next.Associated_Symbol /= null
              and then Next.Enclosing_Region = Unit.Enclosing_Region
              and then Sym_Name (Next.Associated_Symbol) =
                Sym_Name (Unit.Associated_Symbol))
         then
            return True;
         end if;
         Next := Next.Enclosing_Region;
      end loop;
      return False;
   end Is_Within;

   function Is_Formal (T : Type_Sem_Ptr) return Boolean is
   --  Return True for a formal type, in the generic unit itself
      Sym : constant Sym_Ptr := Ancestor (T);
   begin
      return Sym /= null and then Not_Null (Sym.Definition)
        and then Tree_Ptr_Of (Sym.Definition).all in Type_Decl.Tree
        and then Type_Decl."/=" (Type_Decl.Tree (Tree_Ptr_Of
          (Sym.Definition).all).Info.Class, Type_Decl.Not_Formal);
   end Is_Formal;

   function Is_Formal (Op_Sem : Operation_Sem_Ptr) return Boolean is
      P : constant Profile := Profile_Of (Op_Sem);
   begin
      return P.Op /= null and then Operation.Tree (P.Op.all).Is_Generic_Formal;
   end Is_Formal;

   function Is_Literal (Op_Sem : Operation_Sem_Ptr) return Boolean is
   --  Return True for an enumeration literal
      P : constant Profile := Profile_Of (Op_Sem);
      Result : Sym_Ptr;
   begin
      if P.Op = null or else Op_Sem.Associated_Symbol = null
        or else not Lists.Is_Empty (Operation.Tree (P.Op.all).Operation_Inputs)
        or else Lists.Length (Operation.Tree (P.Op.all).Operation_Outputs) /= 1
      then
         return False;
      end if;
      Result := Strict_Ada.Result_Subtype (Op_Sem.Associated_Symbol);
      if Result = null then
         return False;
      end if;
      declare
         Literals : constant Lists.List :=
           Strict_Ada.Literals_Of (Strict_Ada.Declared_Type (Result));
      begin
         return
           Strict_Ada.Declared_Type (Result).Enclosing_Region =
             Op_Sem.Associated_Symbol.Enclosing_Region
           and then
             (for some I in 1 .. Lists.Length (Literals) =>
                Lower (Subtree_Image (Lists.Nth_Element (Literals, I))) =
                  "#" & Lower (Sym_Name (Op_Sem.Associated_Symbol)));
      end;
   end Is_Literal;

   function Is_Intrinsic (Op_Sem : Operation_Sem_Ptr) return Boolean is
   --  Return True for an enumeration literal or a predefined operator, also if
   --  it is renamed.  Units of the library can rename operations of aaa.a2i.
      Entity : constant Operation_Sem_Ptr := Renamed (Op_Sem);
   begin
      return Is_Literal (Entity)
        or else
          (Entity.Associated_Symbol /= null
           and then Entity.Associated_Symbol.Enclosing_Region.Kind /=
             Library_Region_Kind
           and then not Symbols.Is_Strict_Ada_Region
             (Entity.Associated_Symbol.Enclosing_Region)
           and then not Globals.Is_In_Library
             (Find_Source_Pos (Op_Sem.Definition)));
   end Is_Intrinsic;

   type Protected_Part is (Not_Protected, Visible_Part, Local_Part);

   function Part_Of (Op_Sem : Operation_Sem_Ptr) return Protected_Part is
   --  In the body of a protected unit T, its subprogram P is represented by
   --  one that is declared in each of the others, and that calls
   --  T@Body@p (Self@, ...).  The object has T@Op@p if P is visible.
      Def  : constant String := Subtree_Image (Op_Sem.Definition);
      Mark : constant String := "@Body@";
      Place : constant Natural := Ada.Strings.Fixed.Index (Def, Mark);
      First, Last : Natural;
   begin
      if Place = 0 or else Ada.Strings.Fixed.Index (Def, "Self@") = 0
        or else Ada.Strings.Fixed.Index (Sym_Name (Op_Sem.Associated_Symbol),
                                         "@") > 0
      then
         return Not_Protected;
      end if;
      First := Place;
      while First > Def'First and then Def (First - 1) not in
        ' ' | '(' | ASCII.LF
      loop
         First := First - 1;
      end loop;
      Last := Place + Mark'Length;
      while Last < Def'Last and then Def (Last + 1) not in
        ' ' | '(' | ASCII.LF
      loop
         Last := Last + 1;
      end loop;
      return
        (if Strict_Ada.Name_Symbol
           (Identifier.Make
              (Def (First .. Place - 1) & "@Op@"
               & Def (Place + Mark'Length .. Last),
               Find_Source_Pos (Op_Sem.Definition)),
            Op_Sem.Associated_Symbol.Enclosing_Region) /= null
         then Visible_Part else Local_Part);
   end Part_Of;

   -------------------------- Checks --------------------------

   procedure Check_Access
     (Prefix : Optional_Tree; Op_Sem : Operation_Sem_Ptr; T : Type_Sem_Ptr;
      From : Region_Ptr)
   is
   --  Check P'Access of type T, where P denotes Op_Sem
      Wanted : constant Profile := Profile_Of (T);
      Name : constant String := Subtree_Image (Prefix);
      Unit : constant Region_Ptr := Generic_Body (From);
      Part : constant Protected_Part := Part_Of (Op_Sem);
   begin
      if Wanted.Op = null then
         return;
      elsif Is_Intrinsic (Op_Sem) or else Part = Local_Part then
         Report
           (Prefix, "The attribute Access is not allowed for " & Name
            & ", whose convention is Intrinsic (RM 3.10.2 (32/5))");
      elsif Is_Formal (Op_Sem) then
         Report
           (Prefix, "The attribute Access is not allowed for " & Name
            & ", a formal subprogram (RM 6.3.1 (17/3))");
      elsif Part = Visible_Part and then not Is_Protected (Wanted) then
         Report
           (Prefix, Name & " is a protected subprogram, but "
            & Type_Name (T) & " is not an access-to-protected-subprogram type");
      elsif Is_Protected (Wanted) and then Part = Not_Protected then
         Report
           (Prefix, Name & " must be a protected subprogram, since "
            & Type_Name (T) & " is an access-to-protected-subprogram type");
      elsif not Conform (Wanted, Profile_Of (Op_Sem)) then
         Report
           (Prefix, "The profile of " & Name
            & " is not subtype conformant with that of " & Type_Name (T));
      elsif Unit /= null and then not Is_Anonymous (T)
        and then Is_Within (Renamed (Op_Sem).Associated_Symbol, Unit)
        and then
          (Is_Formal (T)
           or else not Is_Within (Ancestor (T), Unit))
      then
         Report
           (Prefix, "The attribute Access is not allowed here for " & Name
            & ", since " & Type_Name (T)
            & " is not declared in this generic unit (RM 3.10.2 (32/5))");
      elsif not Is_Formal (T)
        and then not Is_In_Instance_Body (From)
        and then Level_Of (Renamed (Op_Sem).Associated_Symbol)
          - (if Part = Visible_Part then 1 else 0) > Level_Of_Access (T)
      then
         Report
           (Prefix, Name & " is declared at a deeper level than "
            & Type_Name (T) & " (RM 3.10.2 (32/5))");
      end if;
   end Check_Access;

   procedure Check_Conversion
     (Value : Optional_Tree; Wanted : Profile; T : Type_Sem_Ptr;
      From : Region_Ptr)
   is
   --  Check the conversion of Value to type T, or to an anonymous type if it
   --  is null.  Wanted is the profile of the type.
      Given : constant Type_Sem_Ptr := Resolved_Type (Value);
      Given_Name : constant String :=
        (if Given = null or else Is_Anonymous (Given)
         then "the type of the operand" else Type_Name (Given));
      Target_Name : constant String :=
        (if T = null then "the expected type" else Type_Name (T));
   begin
      if Given = null or else Given = T or else Given.Func_Type_Op_Sem = null
        or else Wanted.Op = null or else Subtree_Image (Value) = "null"
      then
         return;
      elsif Is_Protected (Wanted) /= Is_Protected (Profile_Of (Given)) then
         Report
           (Value, "A value of " & Given_Name
            & " cannot be converted to " & Target_Name
            & ", since only one of them is for protected subprograms");
      elsif not Conform (Wanted, Profile_Of (Given)) then
         Report
           (Value, "The profile of " & Given_Name
            & " is not subtype conformant with that of " & Target_Name);
      elsif T /= null and then not Is_Formal (T) and then not Is_Formal (Given)
        and then not Is_In_Instance_Body (From)
        and then Level_Of_Access (Given) > Level_Of_Access (T)
      then
         Report
           (Value, "The type of the operand has a deeper level than "
            & Target_Name & " (RM 4.6 (24.25/6))");
      end if;
   end Check_Conversion;

   function Designated (Resolved : Optional_Tree) return Operation_Sem_Ptr is
   --  If Resolved is the name of a subprogram, which stands for an access
   --  value, then return the subprogram, else null
      Sem : constant Sem_Ptr := Underlying_Sem_Info (Resolved);
   begin
      if Sem = null then
         return null;
      elsif Sem.all in Operation_Semantic_Info'Class then
         return Operation_Sem_Ptr (Sem);
      elsif Sem.all in Resolved_Operation_Info'Class
        and then Sem.all not in Call_Semantic_Info'Class
      then
         return Resolved_Op_Ptr (Sem).Op_Sem;
      else
         return null;
      end if;
   end Designated;

   function Is_Subprogram (Resolved : Optional_Tree) return Boolean is
     (Designated (Resolved) /= null);

   function Type_Of_Access (OT : Optional_Tree) return Type_Sem_Ptr is
   --  Return the type of the access value.  It belongs to the reference, not
   --  to the subprogram.
      Sem : constant Sem_Ptr := Sem_Ptr (Sem_Info (OT));
   begin
      return
        (if Sem /= null and then Sem.all in Operand_Semantic_Info'Class
         then Operand_Sem_Ptr (Sem).Resolved_Type else null);
   end Type_Of_Access;

   procedure Check_Actuals
     (Call : Invocation.Tree; Op_Sem : Operation_Sem_Ptr; From : Region_Ptr)
   is
   --  Check the implicit conversions to anonymous access-to-subprogram types
      Callee : constant Profile := Profile_Of (Op_Sem);
   begin
      if Callee.Op = null then
         return;
      end if;
      declare
         Inputs : Lists.List renames
           Operation.Tree (Callee.Op.all).Operation_Inputs;
      begin
         for I in 1 .. Lists.Length (Call.Operands) loop
            declare
               Actual : Optional_Tree := Lists.Nth_Element (Call.Operands, I);
               Index : Natural := I;
            begin
               if Not_Null (Actual)
                 and then Tree_Ptr_Of (Actual).all in Reference.Tree
               then
                  Index := 0;
                  for J in 1 .. Lists.Length (Inputs) loop
                     if Tree_Ptr_Of (Lists.Nth_Element (Inputs, J)).all in
                         Param_Decl.Tree
                       and then Lower (Subtree_Image (Param_Decl.Tree
                         (Tree_Ptr_Of (Lists.Nth_Element (Inputs, J)).all)
                           .Name)) =
                         Lower (Subtree_Image (Reference.Tree
                           (Tree_Ptr_Of (Actual).all).Key))
                     then
                        Index := J;
                     end if;
                  end loop;
                  Actual :=
                    Reference.Tree (Tree_Ptr_Of (Actual).all).Referent;
               end if;
               if Index in 1 .. Lists.Length (Inputs)
                 and then Not_Null (Actual)
                 and then Tree_Ptr_Of (Lists.Nth_Element (Inputs, Index)).all
                   in Param_Decl.Tree
                 and then Not_Null (Strict_Ada.Param_Type
                   (Lists.Nth_Element (Inputs, Index)))
               then
                  declare
                     Def : constant Tree_Ptr := Tree_Ptr_Of
                       (Qualifier.Unqualified_Tree (Strict_Ada.Param_Type
                          (Lists.Nth_Element (Inputs, Index))));
                     Resolved : constant Optional_Tree :=
                       Resolved_Tree (Actual);
                  begin
                     if Def.all in Operation.Tree
                       and then Not_Null (Resolved)
                       and then not Is_Subprogram (Resolved)
                     then
                        Check_Conversion
                          (Resolved, (Def, Callee.From), T => null,
                           From => From);
                     end if;
                  end;
               end if;
            end;
         end loop;
      end;
   end Check_Actuals;

   procedure Walk
     (OT : Optional_Tree; From : Region_Ptr; Depth : Natural := 0)
   is
      Resolved : constant Optional_Tree :=
        (if Is_Null (OT) then OT else Resolved_Tree (OT));
      Sem : Sem_Ptr;
   begin
      if Is_Null (Resolved) or else Depth > 100 then
         return;
      end if;
      Sem := Sem_Ptr (Sem_Info (Resolved));
      if Is_Subprogram (Resolved) then
         if Is_Access (Resolved) then
            Check_Access
              (Resolved, Designated (Resolved),
               (if Type_Of_Access (OT) /= null then Type_Of_Access (OT)
                else Type_Of_Access (Resolved)), From);
         end if;
         return;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (Resolved).all;
      begin
         if T in Invocation.Tree and then Sem /= null
           and then Sem.all in Call_Semantic_Info'Class
         then
            Check_Actuals
              (Invocation.Tree (T), Call_Sem_Ptr (Sem).Op_Sem, From);
         elsif T in Invocation.Tree
           and then Invocation."=" (Invocation.Tree (T).Kind,
                                    Invocation.Type_Conversion)
           and then Lists.Length (Invocation.Tree (T).Operands) = 1
           and then Resolved_Type (Resolved) /= null
           and then Resolved_Type (Resolved).Func_Type_Op_Sem /= null
         then
            declare
               Operand : constant Optional_Tree := Resolved_Tree
                 (Lists.Nth_Element (Invocation.Tree (T).Operands, 1));
            begin
               if Not_Null (Operand) and then not Is_Subprogram (Operand) then
                  Check_Conversion
                    (Operand, Profile_Of (Resolved_Type (Resolved)),
                     Resolved_Type (Resolved), From);
               end if;
            end;
         end if;
         for I in 1 .. Num_Operands (T) loop
            declare
               Operand : constant Optional_Tree :=
                 Nth_Operand (T, I);
            begin
               if Not_Null (Operand)
                 and then Resolved_Tree (Operand) /= Resolved
               then
                  Walk (Operand, From, Depth + 1);
               end if;
            end;
         end loop;
      end;
   end Walk;

   procedure Check_Resolved
     (Expr : Optional_Tree; Target : Type_Sem_Ptr; From : Symbols.Region_Ptr)
   is
      Resolved : constant Optional_Tree := Resolved_Tree (Expr);
   begin
      if Not_Null (Resolved) and then Target /= null
        and then Target.Func_Type_Op_Sem /= null
        and then not Protected_Values.Is_Empty
        and then Protected_Values.Contains (Key (Resolved))
      then
         if not Actual_Types.Are_Subtype_Conformant
           (Operation.Tree (Profile_Of (Target).Op.all),
            Profile_Of (Target).From,
            Protected_Values (Key (Resolved)).Op,
            Protected_Values (Key (Resolved)).From)
         then
            Report
              (Protected_Values (Key (Resolved)).Name,
               "The profile of this protected subprogram is not "
               & "subtype conformant with that of " & Type_Name (Target));
         elsif not Is_Formal (Target) and then not Is_In_Instance_Body (From)
           and then Protected_Values (Key (Resolved)).Level >
            Level_Of_Access (Target)
         then
            Report
              (Protected_Values (Key (Resolved)).Name,
               "The protected object is declared at a deeper level "
               & "than " & Type_Name (Target) & " (RM 3.10.2 (32/5))");
         end if;
         return;
      end if;
      if Is_Null (Resolved)
        or else Tree_Ptr_Of (Resolved).all in
          Obj_Decl.Tree | Type_Decl.Tree | Operation.Tree | Module.Tree
        or else
          (Resolved_Type (Resolved) = null and then not Is_Subprogram (Resolved)
           and then Tree_Ptr_Of (Resolved).all not in Invocation.Tree)
      then
         return;  --  A declaration, or statements, whose parts are resolved
      end if;
      Walk (Expr, From);
      if Target /= null and then Target.Func_Type_Op_Sem /= null
        and then not Is_Subprogram (Resolved)
      then
         Check_Conversion (Resolved, Profile_Of (Target), Target, From);
      end if;
   end Check_Resolved;

end PSC.Trees.Semantics.Access_Rules;
