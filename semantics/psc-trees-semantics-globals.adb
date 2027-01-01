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
with Ada.Containers.Vectors;
with Ada.Environment_Variables;
with Ada.Strings.Fixed;
with Ada.Strings.Hash;

with PSC.Source_Positions;
with PSC.Strings;
with PSC.Trees.Annotation;
with PSC.Trees.Assign_Stmt;
with PSC.Trees.Binary;
with PSC.Trees.Block_Stmt;
with PSC.Trees.For_Loop_Construct;
with PSC.Trees.Identifier;
with PSC.Trees.Invocation;
with PSC.Trees.Iterator;
with PSC.Trees.Module;
with PSC.Trees.Operation;
with PSC.Trees.Param_Decl;
with PSC.Trees.Property;
with PSC.Trees.Qualified_Name;
with PSC.Trees.Qualifier;
with PSC.Trees.Reference;
with PSC.Trees.Selection;
with PSC.Trees.Type_Decl;
with PSC.Trees.Unary;
with PSC.Trees.Semantics.Loop_Rules;
with PSC.Trees.Semantics.Static;
with PSC.Trees.Semantics.Strict_Ada;
package body PSC.Trees.Semantics.Globals is

   use PSC.Symbols;
   use type PSC.Symbols.Sym_Index;
   use PSC.Trees.Semantics.Info;
   use type Invocation.Invocation_Kind_Enum;
   use type Operation.Operation_Kind_Enum;

   -------------------- Sets of variables --------------------

   type Path_Element is record
      Name  : Strings.U_String := Strings.Null_U_String;
      --  Name of a component, or null for an index
      Index : Long_Long_Integer := 0;
      Is_Known : Boolean := True;
      --  False for an index that is not static
      Index_Sym : Sym_Ptr := null;
      --  What such an index denotes, if it is a name
   end record;
   package Paths is new Ada.Containers.Vectors (Positive, Path_Element);

   type Item_Kind is
     (All_Variables, Synchronized_Variables, One_Object, One_Package);

   type Item is record
      Kind    : Item_Kind := All_Variables;
      Updates : Boolean := False;
      --  True for the modes "out" and "in out".  The variables can always be
      --  read.
      Sym     : Sym_Ptr := null;
      --  The object or package
      Path    : Paths.Vector;
      --  The component of the object
      Name    : Optional_Tree := Null_Optional_Tree;
   end record;
   package Item_Vectors is new Ada.Containers.Vectors (Positive, Item);

   type Global_Set is record
      Is_Known : Boolean := False;
      --  False for Unspecified
      Items    : Item_Vectors.Vector;
   end record;

   Unspecified : constant Global_Set := (others => <>);
   No_Globals  : constant Global_Set := (Is_Known => True, others => <>);

   package Position_Sets is new Ada.Containers.Indefinite_Hashed_Sets
     (String, Ada.Strings.Hash, "=");
   Reported : Position_Sets.Set;
   --  Where errors have been reported.  The body of a generic unit is
   --  analyzed again for each instance.

   ------------------------- Trees -------------------------

   function Lower (Str : String) return String
     renames Ada.Characters.Handling.To_Lower;

   function Is_Id (OT : Optional_Tree) return Boolean is
     (Not_Null (OT) and then Tree_Ptr_Of (OT).all in Identifier.Tree);

   function Image (Id : Optional_Tree) return String is
     (if Is_Id (Id)
      then Strings.To_String (Identifier.Tree (Tree_Ptr_Of (Id).all).Str)
      else "");

   function Is_Hidden (Sym : Sym_Ptr) return Boolean is
     (for some C of Sym_Name (Sym) => C = '@');
   --  Return True for an entity that the parser has added

   function Is_Call (OT : Optional_Tree; Name : String) return Boolean is
   --  Return True for the internal function call "name" (...)
     (Not_Null (OT) and then Tree_Ptr_Of (OT).all in Invocation.Tree
      and then Image (Invocation.Tree (Tree_Ptr_Of (OT).all).Prefix) =
        '"' & Name & '"');

   function First_Operand (OT : Optional_Tree) return Optional_Tree is
     (Lists.Nth_Element (Invocation.Tree (Tree_Ptr_Of (OT).all).Operands, 1));

   procedure Report (OT : Optional_Tree; Message : String) is
      use Source_Positions;
      Pos : constant Source_Position := Find_Source_Pos (OT);
      Key : constant String := Pos.File'Image & Pos.Line'Image & Pos.Col'Image;
   begin
      if not Reported.Contains (Key) then
         Reported.Insert (Key);
         --  The names in OT are known, so this can't be a consequence of
         --  another error
         Sem_Error (Message, Pos);
      end if;
   end Report;

   function Aspect_Value (Aspects : Lists.List; Mark : String)
     return Optional_Tree is
   --  Return the value of the aspect, or a null tree
   begin
      for I in 1 .. Lists.Length (Aspects) loop
         declare
            Aspect : Trees.Tree'Class renames
              Tree_Ptr_Of (Lists.Nth_Element (Aspects, I)).all;
         begin
            if Aspect in Reference.Tree
              and then Lower (Image (Reference.Tree (Aspect).Key)) = Mark
            then
               return Reference.Tree (Aspect).Referent;
            end if;
         end;
      end loop;
      return Null_Optional_Tree;
   end Aspect_Value;

   function Has_Aspect (Decl : Optional_Tree; Mark : String) return Boolean is
   --  Return True if the Boolean aspect was given for Decl and not as False
   begin
      if Is_Null (Decl)
        or else Is_Null (Tree_Ptr_Of (Decl).Post_Annotation)
      then
         return False;
      end if;
      declare
         Value : constant Optional_Tree := Aspect_Value
           (Annotation.Tree
              (Tree_Ptr_Of (Tree_Ptr_Of (Decl).Post_Annotation).all)
                .Annotations, Mark);
      begin
         return Not_Null (Value)
           and then Lower (Image (Value)) not in "#false" | "false";
      end;
   end Has_Aspect;

   ------------------------ Symbols ------------------------

   function Is_Local_Copy_Of (Region : Region_Ptr; Pack : Sym_Ptr)
     return Boolean is
   --  Return True if Region is that of the block into which the translation
   --  has made Pack, a package that is declared within a subprogram.  The
   --  block has its own symbols for all declarations of the package.
     (Region /= null and then Region.Kind = Block_Stmt_Region_Kind
      and then Region.Associated_Symbol /= null
      and then Region.Associated_Symbol.Kind /= Module_Sym_Kind
      and then Pack /= null and then Pack.Kind = Module_Sym_Kind
      and then Pack.Nested_Region /= null
      and then Pack.Nested_Region.Associated_Symbol /= null
      and then Sym_Full_Name (Region.Associated_Symbol) =
        Sym_Full_Name (Pack.Nested_Region.Associated_Symbol));

   function Is_Local_Package_Region (Region : Region_Ptr) return Boolean is
   --  Return True for the region of such a block
     (Region /= null and then Region.Kind = Block_Stmt_Region_Kind
      and then Region.Enclosing_Region /= null
      and then
        (for some I in 1 .. Num_Symbols_In_Region (Region.Enclosing_Region) =>
           Is_Local_Copy_Of
             (Region, Nth_Symbol_In_Region (Region.Enclosing_Region, I))));

   function Local_Package (Region : Region_Ptr) return Sym_Ptr is
   --  Return the symbol of the package if Region is that of such a block,
   --  else null
   begin
      if Region /= null and then Region.Kind = Block_Stmt_Region_Kind
        and then Region.Enclosing_Region /= null
      then
         for I in 1 .. Num_Symbols_In_Region (Region.Enclosing_Region) loop
            if Is_Local_Copy_Of
              (Region, Nth_Symbol_In_Region (Region.Enclosing_Region, I))
            then
               return Nth_Symbol_In_Region (Region.Enclosing_Region, I);
            end if;
         end loop;
      end if;
      return null;
   end Local_Package;

   function Is_Copy_Of (Copy, Sym : Sym_Ptr) return Boolean is
   --  Return True if Sym is declared in a package within a subprogram, and
   --  Copy is the symbol for the same object in the block for that package
     (Copy /= null and then Sym /= null
      and then Strings."=" (Copy.Str, Sym.Str)
      and then Copy.Kind = Object_Sym_Kind and then Sym.Kind = Object_Sym_Kind
      and then Sym.Enclosing_Region /= null
      and then Sym.Enclosing_Region.Kind = Module_Region_Kind
      and then Is_Local_Copy_Of
        (Copy.Enclosing_Region, Sym.Enclosing_Region.Associated_Symbol));

   function Same_Entity (Left, Right : Sym_Ptr) return Boolean is
   --  A deferred constant has two symbols, and a package has one each for
   --  its declaration, its body and its renamings
     (Left = Right
      or else Is_Copy_Of (Left, Right) or else Is_Copy_Of (Right, Left)
      or else
        (Left /= null and then Right /= null
         and then Left.Kind = Module_Sym_Kind
         and then Right.Kind = Module_Sym_Kind
         and then Left.Nested_Region /= null
         and then Left.Nested_Region = Right.Nested_Region)
      or else
        (Left /= null and then Right /= null and then Left.Kind = Right.Kind
         and then Strings."=" (Left.Str, Right.Str)
         and then Left.Kind in Object_Sym_Kind | Module_Sym_Kind
         and then Left.Enclosing_Region /= null
         and then Right.Enclosing_Region /= null
         and then Left.Enclosing_Region.Kind = Right.Enclosing_Region.Kind
         and then
           (Left.Enclosing_Region = Right.Enclosing_Region
            or else
              (Left.Enclosing_Region.Kind = Module_Region_Kind
               and then Same_Entity
                 (Left.Enclosing_Region.Associated_Symbol,
                  Right.Enclosing_Region.Associated_Symbol)))));

   function Is_Unit_Operation (Sym : Sym_Ptr) return Boolean is
     (Ada.Strings.Fixed.Index (Sym_Name (Sym), "@Op@") > 0
      or else Ada.Strings.Fixed.Index (Sym_Name (Sym), "@Body") > 0
      or else Ada.Strings.Fixed.Index (Sym_Name (Sym), "@Barrier@") > 0);
   --  Return True for an entry or protected operation, or the body of one of
   --  them or of a task

   function Is_Object (Sym : Sym_Ptr) return Boolean is
     (Sym /= null and then Not_Null (Sym.Definition)
      and then
        (Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
         or else Tree_Ptr_Of (Sym.Definition).all in Param_Decl.Tree));

   function Renamed_Object (Sym : Sym_Ptr) return Optional_Tree is
   --  The iterator of a loop is not followed, since the calls that a parallel
   --  loop makes for it are not conflicts
     (if Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
        and then Sym_Name (Sym) /= "@Iterator"
        and then Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Is_Ref
      then Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Obj_Value
      else Null_Optional_Tree);

   function Object_Type (Sym : Sym_Ptr) return Type_Sem_Ptr is
     (if Sym.Sem_Info /= null
        and then Sym.Sem_Info.all in Operand_Semantic_Info'Class
      then Operand_Sem_Ptr (Sym.Sem_Info).Resolved_Type
      else null);

   function Is_Variable (Sym : Sym_Ptr) return Boolean is
   --  Return True if Sym is a variable, or a constant that might have
   --  a variable view
   begin
      if Tree_Ptr_Of (Sym.Definition).all in Param_Decl.Tree then
         return Param_Decl.Param_Is_Var
           (Param_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Kind);
      elsif Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Is_Var then
         return True;
      else
         return Object_Type (Sym) /= null
           and then Static.Has_Controlled_Part (Object_Type (Sym));
      end if;
   end Is_Variable;

   function Op_Of (Sym : Sym_Ptr) return Operation_Sem_Ptr is
     (if Sym /= null and then Sym.Sem_Info /= null
        and then Sym.Sem_Info.all in Operation_Semantic_Info'Class
      then Operation_Sem_Ptr (Sym.Sem_Info)
      else null);

   function Op_Tree (Op_Sem : Operation_Sem_Ptr) return Tree_Ptr is
     (Tree_Ptr_Of (Op_Sem.Definition));

   function Is_Within (Sym : Sym_Ptr; Op_Sem : Operation_Sem_Ptr)
     return Boolean is
   --  Return True if Sym is declared inside the operation
      Region : Region_Ptr := Sym.Enclosing_Region;
      Owner : Operation_Sem_Ptr;
   begin
      while Region /= null loop
         if Region = Op_Sem.Nested_Region or else Region = Op_Sem.Body_Region
         then
            return True;
         end if;
         Owner := Op_Of (Region.Associated_Symbol);
         if Owner /= null
           and then (Owner = Op_Sem or else Owner.Spec_Sem = Op_Sem
                     or else Owner = Op_Sem.Spec_Sem)
         then
            return True;
         end if;
         Region := Region.Enclosing_Region;
      end loop;
      return False;
   end Is_Within;

   function Is_Package_Region (Region : Region_Ptr) return Boolean is
   --  Return True for the region of a package, which is not a module region
   --  if the package is declared within a subprogram
     (Region.Associated_Symbol /= null
      and then Region.Associated_Symbol.Kind = Module_Sym_Kind);

   function Is_State_Of (Sym, Pack : Sym_Ptr) return Boolean is
   --  Return True if Sym is declared in the private part or body of the
   --  package, or in a private descendant
      Child : Sym_Ptr := Sym;
      Region : Region_Ptr;

      function Is_Visible_In_Pack (Sym : Sym_Ptr) return Boolean is
        (for some I in 1 .. Pack.Nested_Region.Syms.Num_Visible =>
           Strings."="
             (Nth_Symbol_In_Region (Pack.Nested_Region, I).Str, Sym.Str));
   begin
      while Child /= null loop
         Region := Child.Enclosing_Region;
         while Region /= null and then not Is_Package_Region (Region)
           and then not Is_Local_Copy_Of (Region, Pack)
         loop
            Region := Region.Enclosing_Region;
         end loop;
         exit when Region = null;
         if not Is_Package_Region (Region) then
            --  In the block that has been made of Pack
            return Child.Enclosing_Region /= Region
              or else Pack.Nested_Region.Syms = null
              or else not Is_Visible_In_Pack (Child);
         end if;
         if Same_Entity (Region.Associated_Symbol, Pack) then
            if Tree_Ptr_Of (Region.Associated_Symbol.Definition).all
              in Module.Tree
              and then not Module.Tree (Tree_Ptr_Of
                (Region.Associated_Symbol.Definition).all).Is_Interface
            then
               return True;  --  In the body
            end if;
            if Child.Kind = Module_Sym_Kind
              and then Not_Null (Child.Definition)
              and then Tree_Ptr_Of (Child.Definition).all in Module.Tree
              and then Not_Null (Prefix (Module.Tree
                (Tree_Ptr_Of (Child.Definition).all).Name))
            then
               --  A child unit.  Its declaration says whether it is private.
               return Module.Tree
                 (Tree_Ptr_Of (Child.Definition).all).Is_Private_Child
                 or else
                   (Child.Sem_Info /= null
                    and then Child.Sem_Info.all in Module_Semantic_Info'Class
                    and then Module_Sem_Ptr (Child.Sem_Info).Other_Part /= null
                    and then Module.Tree (Tree_Ptr_Of (Module_Sem_Ptr
                      (Child.Sem_Info).Other_Part.Definition).all)
                        .Is_Private_Child);
            end if;
            return Region.Syms /= null
              and then Child.Enclosing_Region = Region
              and then Child.Index > Region.Syms.Num_Visible;
         end if;
         Child := Region.Associated_Symbol;
      end loop;
      return False;
   end Is_State_Of;

   ------------------ Synchronized variables ------------------

   function Is_Synchronized_Type (Sym : Sym_Ptr; Depth : Natural := 0)
     return Boolean;
   --  Return True if objects of the type are synchronized (RM 9.10), or all
   --  of their components are

   function Is_Unit_Type (Sym : Sym_Ptr) return Boolean is
   --  Return True for a task or protected type
     (Sym /= null and then Sym.Enclosing_Region /= null
      and then Lookup_In_Region
        (Sym.Enclosing_Region, Strings.String_Lookup
           (Sym_Name (Sym) & "@Self")) /= null);

   function Is_Synchronized (Comp : Sym_Ptr; Depth : Natural := 0)
     return Boolean is
   --  Return True for such an object or component
     (Has_Aspect (Comp.Definition, "atomic")
      or else Has_Aspect (Comp.Definition, "atomic_components")
      or else Is_Synchronized_Type
        (Strict_Ada.Symbol_Type (Comp), Depth + 1));

   function Is_Synchronized_Type (Sym : Sym_Ptr; Depth : Natural := 0)
     return Boolean
   is
      Its_Type : constant Sym_Ptr :=
        (if Sym = null then null else Strict_Ada.Declared_Type (Sym));

      function Unit_Name (Name : String) return String is
      --  The type of a single protected object T is T@Unit
        (if Name'Length > 5
           and then Name (Name'Last - 4 .. Name'Last) = "@Unit"
         then Name (Name'First .. Name'Last - 5) else Name);

      function Is_Discriminant (Comp : Sym_Ptr) return Boolean is
         Func : constant Operation_Sem_Ptr :=
           Op_Of (Strict_Ada.Find (Its_Type, "Constrain"));
      begin
         if Func = null then
            return False;
         end if;
         declare
            Inputs : constant Lists.List :=
              Operation.Tree (Op_Tree (Func).all).Operation_Inputs;
         begin
            return
              (for some I in 1 .. Lists.Length (Inputs) =>
                 Lower (Image (Param_Decl.Tree (Tree_Ptr_Of
                   (Lists.Nth_Element (Inputs, I)).all).Name)) =
                     Lower (Sym_Name (Comp)));
         end;
      end Is_Discriminant;

      Unit : Sym_Ptr;
      Num_Components : Natural := 0;
   begin
      if Its_Type = null or else Its_Type.Enclosing_Region = null
        or else Depth > 20
      then
         return False;
      elsif Has_Aspect (Its_Type.Definition, "atomic")
        or else Has_Aspect (Its_Type.Definition, "atomic_components")
        or else Lookup_In_Region
          (Its_Type.Enclosing_Region, Strings.String_Lookup
             (Unit_Name (Sym_Name (Its_Type)) & "@Self")) /= null
        --  A task or protected type
      then
         return True;
      elsif Strict_Ada.Is_Array (Its_Type) then
         return Is_Synchronized_Type
           (Strict_Ada.Find
              (Strict_Ada.Row_Type (Its_Type, 20), "Comp"), Depth + 1);
      elsif Strict_Ada.Is_Record (Its_Type) then
         Unit := Lookup_In_Region (Its_Type.Enclosing_Region, Its_Type.Str);
         while Unit /= null loop
            if Unit.Kind = Module_Sym_Kind and then Unit.Nested_Region /= null
            then
               for I in 1 .. Num_Symbols_In_Region (Unit.Nested_Region) loop
                  declare
                     Comp : constant Sym_Ptr :=
                       Nth_Symbol_In_Region (Unit.Nested_Region, I);
                  begin
                     if Is_Object (Comp) and then not Is_Hidden (Comp)
                       and then Tree_Ptr_Of (Comp.Definition).all
                         in Obj_Decl.Tree
                       and then not Is_Discriminant (Comp)
                     then
                        Num_Components := Num_Components + 1;
                        if not Is_Synchronized (Comp, Depth) then
                           return False;
                        end if;
                     end if;
                  end;
               end loop;
            end if;
            Unit := Next_Homonym_In_Region (Unit);
         end loop;
         return Num_Components > 0;
      end if;
      return False;
   end Is_Synchronized_Type;

   function Is_Synchronized (Sym : Sym_Ptr; Path : Paths.Vector)
     return Boolean
   is
      Next : Sym_Ptr;
   begin
      if Is_Synchronized (Sym) then
         return True;
      end if;
      Next := Strict_Ada.Symbol_Type (Sym);
      for Element of Path loop
         exit when Next = null;
         if Strings."/=" (Element.Name, Strings.Null_U_String) then
            declare
               Comp : constant Sym_Ptr := Strict_Ada.Component
                 (Next, Identifier.Make
                    (Element.Name, Source_Positions.Null_Source_Position));
            begin
               if Comp = null then
                  return False;
               elsif Is_Synchronized (Comp) then
                  return True;
               end if;
               Next := Strict_Ada.Symbol_Type (Comp);
            end;
         else
            Next := Strict_Ada.Find
              (Next,
               (if Strict_Ada.Find (Next, "Row") /= null then "Row"
                else "Comp"));
            if Is_Synchronized_Type (Next) then
               return True;
            end if;
         end if;
      end loop;
      return False;
   end Is_Synchronized;

   -------------------- Names of globals --------------------

   procedure Find_Global_Name
     (Name : Optional_Tree; From : Region_Ptr; Result : in out Item;
      Problem : out Optional_Tree; Depth : Natural := 0)
   is
   --  Set Kind, Sym and Path of Result.  If Name does not statically denote
   --  an object or package, then set Problem to the tree where the problem is.

      Sym : Sym_Ptr;
      Elements : Lists.List;

      function Current_Instance (Unit : Sym_Ptr) return Sym_Ptr is
      --  Within an instance, the name of the generic unit denotes the
      --  instance
         Region : Region_Ptr := From;
      begin
         while Region /= null loop
            if Is_Package_Region (Region)
              and then Tree_Ptr_Of (Region.Associated_Symbol.Definition).all
                in Module.Tree
            then
               declare
                  Generic_Name : Optional_Tree := Module.Tree (Tree_Ptr_Of
                    (Region.Associated_Symbol.Definition).all).Instance_Of;
               begin
                  if Not_Null (Generic_Name)
                    and then Tree_Ptr_Of (Generic_Name).all in Invocation.Tree
                  then
                     Generic_Name := Invocation.Tree
                       (Tree_Ptr_Of (Generic_Name).all).Prefix;
                  end if;
                  if Not_Null (Generic_Name)
                    and then
                      (Same_Entity
                         (Unit, Strict_Ada.Name_Symbol
                            (Generic_Name,
                             Region.Associated_Symbol.Enclosing_Region))
                       or else
                         --  The name might not be visible from there
                         (Unit.Kind = Module_Sym_Kind
                          and then Lower (Strings.Simple_Name
                            (Subtree_Image (Generic_Name))) =
                              Lower (Sym_Name (Unit))))
                  then
                     return Region.Associated_Symbol;
                  end if;
               end;
            end if;
            Region := Region.Enclosing_Region;
         end loop;
         return Unit;
      end Current_Instance;

      procedure Find_Index (Index : Optional_Tree; Array_Type : Sym_Ptr;
        Dimension : Positive) is
         Value, First, Last : Long_Long_Integer;
         Known : Boolean;

         procedure Find_Bound (Which : String; Bound : out Long_Long_Integer)
         is
            OT : constant Optional_Tree := Strict_Ada.Bound
              (Array_Type, Which, Dimension, From, Find_Source_Pos (Index));
         begin
            Bound := 0;
            if Known and then Not_Null (OT) then
               Strict_Ada.Evaluate (OT, From, Bound, Known);
            else
               Known := False;
            end if;
         end Find_Bound;
      begin
         Strict_Ada.Evaluate (Index, From, Value, Known);
         Find_Bound ("First", First);
         Find_Bound ("Last", Last);
         if not Known or else Value not in First .. Last then
            Problem := Name;
         else
            Result.Path.Append
              (Path_Element'(Index => Value, others => <>));
         end if;
      end Find_Index;
   begin
      Problem := Null_Optional_Tree;
      if Is_Null (Name) or else Depth > 20 then
         Problem := Name;
         return;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
      begin
         if T in Identifier.Tree | Selection.Tree | Qualified_Name.Tree then
            Sym := Strict_Ada.Name_Symbol (Name, From);
         end if;
         if Is_Object (Sym) then
            if Not_Null (Renamed_Object (Sym)) then
               Find_Global_Name
                 (Renamed_Object (Sym), Sym.Enclosing_Region, Result, Problem,
                  Depth + 1);
            else
               Result.Kind := One_Object;
               Result.Sym := Sym;
            end if;
         elsif Sym /= null then
            if Sym.Kind = Module_Sym_Kind and then Not_Null (Sym.Definition)
              and then Tree_Ptr_Of (Sym.Definition).all in Module.Tree
              and then not Module.Tree
                (Tree_Ptr_Of (Sym.Definition).all).Treat_As_Type
            then
               if Not_Null
                 (Module.Tree (Tree_Ptr_Of (Sym.Definition).all).Renamed)
               then
                  Find_Global_Name
                    (Module.Tree (Tree_Ptr_Of (Sym.Definition).all).Renamed,
                     Sym.Enclosing_Region, Result, Problem, Depth + 1);
               else
                  Result.Kind := One_Package;
                  Result.Sym := Current_Instance (Sym);
               end if;
            else
               Problem := Name;
            end if;
         elsif T in Selection.Tree then
            Find_Global_Name
              (Selection.Tree (T).Prefix, From, Result, Problem, Depth + 1);
            if Is_Null (Problem) then
               Sym := Strict_Ada.Subtype_Of (Selection.Tree (T).Prefix, From);
               if Result.Kind /= One_Object or else Sym = null
                 or else Strict_Ada.Designated_Type (Sym) /= null
               then
                  Problem := Name;
                  return;
               end if;
               Sym := Strict_Ada.Component (Sym, Selection.Tree (T).Selector);
               if not Is_Object (Sym)
                 or else Tree_Ptr_Of (Sym.Definition).all not in Obj_Decl.Tree
                 or else Not_Null (Obj_Decl.Tree
                   (Tree_Ptr_Of (Sym.Definition).all).Presence)
               then
                  --  Not a component, or one in a variant part
                  Problem := Name;
               else
                  Result.Path.Append
                    (Path_Element'(Name => Sym.Str, others => <>));
               end if;
            end if;
         elsif T in Invocation.Tree and then not Is_Call (Name, "deref")
           and then Not_Null (Invocation.Tree (T).Prefix)
         then
            Find_Global_Name
              (Invocation.Tree (T).Prefix, From, Result, Problem, Depth + 1);
            if Is_Null (Problem) then
               Sym := Strict_Ada.Subtype_Of
                 (Invocation.Tree (T).Prefix, From);
               Elements := Invocation.Tree (T).Operands;
               if Result.Kind /= One_Object or else Sym = null
                 or else not Strict_Ada.Is_Array (Sym)
               then
                  Problem := Name;
                  return;
               end if;
               for I in 1 .. Lists.Length (Elements) loop
                  Find_Index (Lists.Nth_Element (Elements, I), Sym, I);
                  exit when Not_Null (Problem);
               end loop;
            end if;
         else
            Problem := Name;
         end if;
      end;
   end Find_Global_Name;

   function Is_Unspecified (Value : Optional_Tree) return Boolean is
     (Is_Null (Value)
      or else
        (Image (Value) /= "null"
         and then
           (Tree_Ptr_Of (Value).all not in Invocation.Tree
            or else Image (Invocation.Tree
              (Tree_Ptr_Of (Value).all).Prefix) /= "Global@")));

   function Is_Overriding (Mode : String) return Boolean is
   --  Return True for the mode of a formal parameter (RM H.7)
     (Mode in "overriding in" | "overriding out" | "overriding in out");

   function Set_Of
     (Value : Optional_Tree; From : Region_Ptr; Diagnose : Boolean := False)
      return Global_Set
   is
   --  Return the set for a global_aspect_definition.  If Diagnose, then
   --  report the errors in it.
      Result : Global_Set;
      Elements : Lists.List;

      procedure Add_Name (Name : Optional_Tree; Updates : Boolean) is
         Next : Item := (Updates => Updates, Name => Name, others => <>);
         Problem : Optional_Tree;
      begin
         if Image (Name) = "all@" then
            Next.Kind := All_Variables;
         elsif Image (Name) = "synchronized@" then
            Next.Kind := Synchronized_Variables;
         else
            Find_Global_Name (Name, From, Next, Problem);
            if Not_Null (Problem) then
               if Diagnose then
                  Report
                    (Name, "A name in a Global aspect must statically denote "
                     & "an object or a package");
               end if;
               return;
            end if;
            if Diagnose then
               for Other of Result.Items loop
                  if Other.Kind = Next.Kind
                    and then Same_Entity (Other.Sym, Next.Sym)
                    and then Paths."=" (Other.Path, Next.Path)
                  then
                     Report
                       (Name, Subtree_Image (Name)
                        & " is named twice in the Global aspect");
                  end if;
               end loop;
            end if;
         end if;
         Result.Items.Append (Next);
      end Add_Name;
   begin
      if Is_Unspecified (Value) then
         return Unspecified;
      elsif Image (Value) = "null" then
         return No_Globals;
      end if;
      Result.Is_Known := True;
      Elements := Invocation.Tree (Tree_Ptr_Of (Value).all).Operands;
      for I in 1 .. Lists.Length (Elements) loop
         declare
            Element : Reference.Tree renames Reference.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Elements, I)).all);
            Mode : constant String := Image (Element.Key);
            Names : constant Lists.List := Invocation.Tree
              (Tree_Ptr_Of (Element.Referent).all).Operands;
         begin
            if Diagnose
              and then (for some J in 1 .. I - 1 => Image (Reference.Tree
                (Tree_Ptr_Of (Lists.Nth_Element (Elements, J)).all).Key) =
                  Mode)
            then
               Report
                 (Element.Key, "The mode """ & Mode
                  & """ is given twice in the Global aspect");
            end if;
            if not Is_Overriding (Mode) then
               for J in 1 .. Lists.Length (Names) loop
                  Add_Name (Lists.Nth_Element (Names, J), Mode /= "in");
               end loop;
            end if;
         end;
      end loop;
      return Result;
   end Set_Of;

   --------------------- Aspects of entities ---------------------

   function Is_Child_Unit (Sym : Sym_Ptr) return Boolean is
   --  Return True for a child library package.  Its parent doesn't enclose
   --  it, as far as the defaults of aspects are concerned.
     (Sym /= null and then Not_Null (Sym.Definition)
      and then Tree_Ptr_Of (Sym.Definition).all in Module.Tree
      and then not Is_Id
        (Module.Tree (Tree_Ptr_Of (Sym.Definition).all).Name));

   function Unit_Default
     (From : Region_Ptr; Explicit_Only : Boolean := False) return Global_Set
   is
   --  Return the default for an entity declared in From: that of the
   --  enclosing library unit if this is at library level, else Unspecified.
   --  This is null for a pure unit, unless Explicit_Only.
      Region : Region_Ptr := From;

      function Aspect_Of (Sym : Sym_Ptr) return Global_Set is
         Value : Optional_Tree;
      begin
         if Sym = null or else Is_Null (Sym.Definition)
           or else Tree_Ptr_Of (Sym.Definition).all not in Module.Tree
         then
            return Unspecified;
         end if;
         Value := Aspect_Value
           (Module.Tree (Tree_Ptr_Of (Sym.Definition).all).Aspects, "global");
         if Is_Null (Value) and then not Explicit_Only
           and then Not_Null (Aspect_Value (Module.Tree
             (Tree_Ptr_Of (Sym.Definition).all).Aspects, "pure"))
         then
            return No_Globals;
         end if;
         return Set_Of
           (Value,
            (if Sym.Nested_Region /= null then Sym.Nested_Region
             else Sym.Enclosing_Region));
      end Aspect_Of;
   begin
      while Region /= null and then Region.Kind = Module_Region_Kind loop
         declare
            Sym : constant Sym_Ptr := Region.Associated_Symbol;
            Result : Global_Set := Aspect_Of (Sym);
         begin
            if not Result.Is_Known and then Sym /= null
              and then Sym.Sem_Info /= null
              and then Sym.Sem_Info.all in Module_Semantic_Info'Class
              and then Module_Sem_Ptr (Sym.Sem_Info).Other_Part /= null
            then
               --  The aspect is that of the declaration
               Result := Aspect_Of
                 (Module_Sem_Ptr (Sym.Sem_Info).Other_Part
                    .Associated_Symbol);
            end if;
            if Result.Is_Known then
               return Result;
            elsif Is_Child_Unit (Sym) then
               return Unspecified;
            end if;
         end;
         Region := Region.Enclosing_Region;
      end loop;
      return Unspecified;
   end Unit_Default;

   function Next_Equivalent (Op_Sem : Operation_Sem_Ptr)
     return Operation_Sem_Ptr is
   --  Return what Op_Sem renames, or null
     (Op_Sem.Equiv_To);

   function Declaration (Op_Sem : Operation_Sem_Ptr) return Operation_Sem_Ptr
     is (if Op_Sem.Spec_Sem /= null then Op_Sem.Spec_Sem else Op_Sem);

   function Represented (Op_Sem : Operation_Sem_Ptr) return Operation_Sem_Ptr
   is
   --  A call of a subprogram P can be changed to a call of a hidden one, such
   --  as P@Access, P@Checked, P@Timed, P@Access@Timed or P@Requeue; see
   --  ada_strict.y.  If Op_Sem is that of a hidden one, then return that of P,
   --  which has the same source position, else Op_Sem.
      Name : constant String :=
        (if Op_Sem.Associated_Symbol = null then ""
         else Sym_Name (Op_Sem.Associated_Symbol));
      At_Pos : constant Natural := Ada.Strings.Fixed.Index (Name, "@");
      Suffix : constant String :=
        (if At_Pos <= Name'First then ""
         else Lower (Name
           (Ada.Strings.Fixed.Index (Name, "@", Ada.Strings.Backward)
              .. Name'Last)));
      Sym : Sym_Ptr;
   begin
      if Suffix not in "@access" | "@checked" | "@timed" | "@requeue"
        or else Op_Sem.Associated_Symbol.Enclosing_Region = null
      then
         return Op_Sem;
      end if;
      Sym := Lookup_In_Region
        (Op_Sem.Associated_Symbol.Enclosing_Region,
         Strings.String_Lookup (Name (Name'First .. At_Pos - 1)));
      while Sym /= null loop
         if Sym.Kind = Operation_Sym_Kind
           and then Op_Of (Sym) /= null
           and then Source_Positions."="
             (Sym.Source_Pos, Op_Sem.Associated_Symbol.Source_Pos)
         then
            return Declaration (Op_Of (Sym));
         end if;
         Sym := Next_Homonym_In_Region (Sym);
      end loop;
      return Op_Sem;
   end Represented;

   function Aspects_Of (Op_Sem : Operation_Sem_Ptr) return Lists.List is
     (if Is_Null (Op_Sem.Definition)
        or else Op_Tree (Op_Sem).all not in Operation.Tree
      then Lists.Empty_List
      else Operation.Tree (Op_Tree (Op_Sem).all).Aspects);

   function Region_Of (Op_Sem : Operation_Sem_Ptr) return Region_Ptr is
   --  The region where the names in its aspects are looked up
     (if Op_Sem.Nested_Region /= null then Op_Sem.Nested_Region
      elsif Op_Sem.Associated_Symbol /= null
      then Op_Sem.Associated_Symbol.Enclosing_Region
      else null);

   function Own_Aspect
     (Op_Sem : Operation_Sem_Ptr; Class_Wide : Boolean := False)
      return Optional_Tree
   is
   --  Return the value of Global that is given for Op_Sem, or a null tree.
   --  If Class_Wide, then return that of Global'Class if there is one.
      Aspects : constant Lists.List := Aspects_Of (Declaration (Op_Sem));
      Result : Optional_Tree;
   begin
      if Class_Wide then
         Result := Aspect_Value (Aspects, "global'class");
      end if;
      return
        (if Not_Null (Result) then Result
         else Aspect_Value (Aspects, "global"));
   end Own_Aspect;

   function Is_In_Strict_Ada (Op_Sem : Operation_Sem_Ptr) return Boolean is
   --  Return True if Op_Sem is declared in strict Ada.  The region of a
   --  library subprogram is that of the library, which tells nothing.
     (Is_Strict_Ada_Region (Op_Sem.Associated_Symbol.Enclosing_Region)
      or else (Op_Sem.Body_Region /= null
               and then Is_Strict_Ada_Region (Op_Sem.Body_Region))
      or else (Op_Sem.Nested_Region /= null
               and then Is_Strict_Ada_Region (Op_Sem.Nested_Region)));

   function Unquoted (Name : String) return String is
     (Lower (if Name'Length > 2 and then Name (Name'First) = '"'
             then Name (Name'First + 1 .. Name'Last - 1) else Name));

   function Overrides_Mode (Value : Optional_Tree; Name : String)
     return Boolean is
   --  Return True if Value, a list of modes and names, has the parameter
   --  Name with an overriding mode that is not "in"
      Elements : constant Lists.List :=
        Invocation.Tree (Tree_Ptr_Of (Value).all).Operands;
   begin
      for I in 1 .. Lists.Length (Elements) loop
         declare
            Element : Reference.Tree renames Reference.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Elements, I)).all);
            Names : constant Lists.List := Invocation.Tree
              (Tree_Ptr_Of (Element.Referent).all).Operands;
         begin
            if Image (Element.Key) in "overriding out" | "overriding in out"
              and then
                (for some J in 1 .. Lists.Length (Names) =>
                   Lower (Image (Lists.Nth_Element (Names, J))) = Name)
            then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Overrides_Mode;

   function Set_For
     (Op_Sem : Operation_Sem_Ptr; Class_Wide : Boolean := False;
      Explicit_Only : Boolean := False) return Global_Set
   is
      Next : Operation_Sem_Ptr := Op_Sem;
   begin
      for I in 1 .. 20 loop
         exit when Next = null;
         Next := Declaration (Next);
         if Next_Equivalent (Next) = null then
            Next := Represented (Next);
         end if;
         if Not_Null (Own_Aspect (Next, Class_Wide)) then
            return Set_Of (Own_Aspect (Next, Class_Wide), Region_Of (Next));
         elsif Next_Equivalent (Next) = null then
            if Next.Associated_Symbol = null then
               return Unspecified;
            elsif not Is_In_Strict_Ada (Next)
              or else
                (Is_Hidden (Next.Associated_Symbol)
                 and then not Is_Unit_Operation (Next.Associated_Symbol))
            then
               --  A predefined operator, or a part of the implementation
               return No_Globals;
            else
               return Unit_Default
                 (Next.Associated_Symbol.Enclosing_Region, Explicit_Only);
            end if;
         end if;
         Next := Next_Equivalent (Next);
      end loop;
      return Unspecified;
   end Set_For;

   function Subprogram_Type (Sym : Sym_Ptr) return Sym_Ptr is
   --  If Sym is an access-to-subprogram type, or a subtype of one, then
   --  return the symbol of the type, else null.  Leave out anonymous types.
      Result : Sym_Ptr;
   begin
      if Sym = null or else Sym.Enclosing_Region = null
        or else not Is_Strict_Ada_Region (Sym.Enclosing_Region)
      then
         return null;
      end if;
      Result := Strict_Ada.Declared_Type (Sym);
      if Result /= null and then Not_Null (Result.Definition)
        and then not Is_Hidden (Result)
        --  An anonymous type
        and then Tree_Ptr_Of (Result.Definition).all in Type_Decl.Tree
      then
         declare
            Def : constant Optional_Tree := Qualifier.Unqualified_Tree
              (Type_Decl.Tree
                 (Tree_Ptr_Of (Result.Definition).all).Type_Definition);
         begin
            if Not_Null (Def)
              and then Tree_Ptr_Of (Def).all in Operation.Tree
            then
               return Result;
            end if;
         end;
      end if;
      return null;
   end Subprogram_Type;

   function Set_For_Type (Sym : Sym_Ptr) return Global_Set is
   --  Return the Global aspect of the access-to-subprogram type Sym
      Value : constant Optional_Tree := Aspect_Value
        (Operation.Tree (Tree_Ptr_Of (Qualifier.Unqualified_Tree
           (Type_Decl.Tree
              (Tree_Ptr_Of (Sym.Definition).all).Type_Definition)).all)
                .Aspects, "global");
   begin
      return
        (if Not_Null (Value) then Set_Of (Value, Sym.Enclosing_Region)
         else Unit_Default (Sym.Enclosing_Region));
   end Set_For_Type;

   ------------------------ Nonblocking ------------------------

   function Is_Unknown_Formal (Op_Sem : Operation_Sem_Ptr) return Boolean;

   function Region_Allows_Blocking
     (From : Region_Ptr; Explicit_Only : Boolean := False) return Boolean;
   --  Return True if the innermost program unit that encloses From, or is
   --  From, allows blocking.  A pure library unit doesn't, unless
   --  Explicit_Only.

   function Aspect_Is_True (Value : Optional_Tree; From : Region_Ptr)
     return Boolean
   is
   --  Return the value of the aspect.  If it isn't known, then an error has
   --  been reported.
      Known : Boolean;
      Result : constant Boolean :=
        Loop_Rules.Static_Boolean (Value, From, Known);
   begin
      return Result and then Known;
   end Aspect_Is_True;

   function Is_Null (Op_Sem : Operation_Sem_Ptr) return Boolean is
      Set : constant Global_Set := Set_For (Op_Sem);
   begin
      return Set.Is_Known and then Set.Items.Is_Empty;
   end Is_Null;

   function Is_Blocking_Primitive (Sym : Sym_Ptr) return Boolean is
   --  Return True for the operations that statements of tasking are
   --  translated to
     (Sym.Enclosing_Region /= null
      and then Sym.Enclosing_Region.Associated_Symbol /= null
      and then Lower (Sym_Name (Sym.Enclosing_Region.Associated_Symbol)) =
        "tasking"
      and then not Is_Strict_Ada_Region (Sym.Enclosing_Region)
      and then Lower (Sym_Name (Sym)) in
        "delay_for" | "abort_task" | "begin_select" | "begin_timed_call"
          | "begin_conditional_call" | "asynchronous" | "accept_one"
          | "accept_call");

   function Is_Entry (Op_Sem : Operation_Sem_Ptr) return Boolean is
     (Not_Null (Op_Sem.Definition)
      and then Op_Tree (Op_Sem).all in Operation.Tree
      and then Operation.Tree (Op_Tree (Op_Sem).all).Is_Entry);

   function Is_Iterator_Primitive (Op_Sem : Operation_Sem_Ptr) return Boolean
   is
   --  Return True for First, Next and so on of an instance of
   --  Ada.Iterator_Interfaces, which has Nonblocking => False.  A loop over a
   --  container calls them, and those of containers have to be nonblocking
   --  (RM A.18), but the class-wide type doesn't tell.
     (Not_Null (Op_Sem.Definition)
      and then Ada.Strings.Fixed.Index
        (Strings.To_String
           (Strings.To_U_String (Find_Source_Pos (Op_Sem.Definition).File)),
         "ada-iterator_interfaces") > 0);

   function Allows_Blocking
     (Op_Sem : Operation_Sem_Ptr; Explicit_Only : Boolean := False;
      Depth : Natural := 0) return Boolean
   is
      Next : Operation_Sem_Ptr := Op_Sem;
      Is_Inherited, Inherited_Value : Boolean := False;

      procedure Check_Overridden (Old : Sym_Ptr) is
      begin
         if Op_Of (Old) /= null
           and then not Is_Iterator_Primitive (Declaration (Op_Of (Old)))
         then
            Is_Inherited := True;
            Inherited_Value := Inherited_Value
              or else not Allows_Blocking
                (Op_Of (Old), Explicit_Only, Depth + 1);
         end if;
      end Check_Overridden;
   begin
      for I in 1 .. 20 loop
         exit when Next = null or else Depth > 20;
         Next := Declaration (Next);
         if Next_Equivalent (Next) = null then
            Next := Represented (Next);
         end if;
         if Not_Null (Next.Definition)
           and then Op_Tree (Next).all in Operation.Tree
           and then Operation."="
             (Operation.Tree (Op_Tree (Next).all).Operation_Kind,
              Operation.Lambda_Operation)
         then
            --  The body of a loop, which is checked where it is
            return False;
         elsif Is_Entry (Next) then
            return True;
         end if;
         declare
            Value : constant Optional_Tree :=
              Aspect_Value (Aspects_Of (Next), "nonblocking");
         begin
            if Not_Null (Value) then
               return not Aspect_Is_True (Value, Region_Of (Next));
            end if;
         end;
         if Next_Equivalent (Next) = null then
            if Next.Associated_Symbol = null
              or else Is_Iterator_Primitive (Next)
            then
               return False;
            elsif Is_Blocking_Primitive (Next.Associated_Symbol) then
               return True;
            elsif not Is_In_Strict_Ada (Next)
              or else
                (Is_Hidden (Next.Associated_Symbol)
                 and then not Is_Unit_Operation (Next.Associated_Symbol))
            then
               --  A predefined operator, or a part of the implementation
               return False;
            end if;
            if Next.Originating_Operation /= null
              and then Next.Originating_Operation /= Next
              and then Next.Originating_Operation.Associated_Symbol /= null
            then
               --  Inherited from the parent type; RM 9.5 (29/5)
               return Allows_Blocking
                 (Next.Originating_Operation, Explicit_Only, Depth + 1);
            end if;
            if Next.Associated_Symbol.Enclosing_Region /= null
              and then Next.Associated_Symbol.Enclosing_Region.Kind =
                Module_Region_Kind
              and then not Is_Hidden (Next.Associated_Symbol)
            then
               Strict_Ada.Visit_Overridden
                 (Next.Associated_Symbol, Check_Overridden'Access);
               if Is_Inherited then
                  return not Inherited_Value;
               end if;
            end if;
            return Region_Allows_Blocking
              (Next.Associated_Symbol.Enclosing_Region, Explicit_Only);
         end if;
         Next := Next_Equivalent (Next);
      end loop;
      return False;
   end Allows_Blocking;

   function Region_Allows_Blocking
     (From : Region_Ptr; Explicit_Only : Boolean := False) return Boolean
   is
      Region : Region_Ptr := From;

      function Aspects_Of (Sym : Sym_Ptr) return Lists.List is
        (if Sym = null or else Is_Null (Sym.Definition)
           or else Tree_Ptr_Of (Sym.Definition).all not in Module.Tree
         then Lists.Empty_List
         else Module.Tree (Tree_Ptr_Of (Sym.Definition).all).Aspects);
   begin
      while Region /= null loop
         declare
            Pack : constant Sym_Ptr := Local_Package (Region);
            Sym : Sym_Ptr :=
              (if Pack /= null then Pack else Region.Associated_Symbol);
         begin
            if Region.Kind = Module_Region_Kind or else Pack /= null then
               for I in 1 .. 2 loop
                  if Not_Null (Aspect_Value (Aspects_Of (Sym), "nonblocking"))
                  then
                     return not Aspect_Is_True
                       (Aspect_Value (Aspects_Of (Sym), "nonblocking"),
                        Region);
                  elsif not Explicit_Only
                    and then Not_Null (Aspect_Value (Aspects_Of (Sym), "pure"))
                  then
                     return False;
                  end if;
                  exit when Sym = null or else Sym.Sem_Info = null
                    or else Sym.Sem_Info.all not in Module_Semantic_Info'Class
                    or else Module_Sem_Ptr (Sym.Sem_Info).Other_Part = null;
                  --  The aspect is that of the declaration
                  Sym := Module_Sem_Ptr (Sym.Sem_Info).Other_Part
                           .Associated_Symbol;
               end loop;
               if Pack = null and then Is_Child_Unit (Sym) then
                  return True;
               end if;
            elsif Region.Kind in Operation_Param_Region_Kind
              | Operation_Body_Region_Kind
              and then Op_Of (Sym) /= null
              and then (not Is_Hidden (Sym) or else Is_Unit_Operation (Sym))
            then
               return Allows_Blocking (Op_Of (Sym), Explicit_Only);
            end if;
         end;
         Region := Region.Enclosing_Region;
      end loop;
      return True;
   end Region_Allows_Blocking;

   function Type_Allows_Blocking (Sym : Sym_Ptr) return Boolean is
   --  Return True if a call through a value of the access-to-subprogram type
   --  Sym allows blocking
      Value : constant Optional_Tree := Aspect_Value
        (Operation.Tree (Tree_Ptr_Of (Qualifier.Unqualified_Tree
           (Type_Decl.Tree
              (Tree_Ptr_Of (Sym.Definition).all).Type_Definition)).all)
                .Aspects, "nonblocking");
   begin
      return
        (if Not_Null (Value)
         then not Aspect_Is_True (Value, Sym.Enclosing_Region)
         else Region_Allows_Blocking (Sym.Enclosing_Region));
   end Type_Allows_Blocking;

   Marker : constant String := "@Blocking";
   --  T@Blocking is a function made by the parser if T, a type or subtype,
   --  has the aspect

   function Marker_Of (Sym : Sym_Ptr) return Operation_Sem_Ptr is
     (Op_Of (Lookup_In_Region
        (Sym.Enclosing_Region,
         Strings.String_Lookup (Sym_Name (Sym) & Marker))));

   function Subtype_Allows_Blocking (Sym : Sym_Ptr; Depth : Natural := 0)
     return Boolean is
   --  Return True if the aspect of the type or subtype Sym is False
   begin
      if Sym = null or else Sym.Enclosing_Region = null or else Depth > 20
        or else not Is_Strict_Ada_Region (Sym.Enclosing_Region)
        or else Strict_Ada.Is_Base_Subtype (Sym)
      then
         return False;
      elsif Marker_Of (Sym) /= null then
         return Allows_Blocking (Marker_Of (Sym));
      elsif Strict_Ada.Parent (Sym) /= null then
         return Subtype_Allows_Blocking (Strict_Ada.Parent (Sym), Depth + 1);
      else
         return Region_Allows_Blocking (Sym.Enclosing_Region);
      end if;
   end Subtype_Allows_Blocking;

   package Open_Lists is new Ada.Containers.Vectors (Positive, Sym_Ptr);

   Open_Prefixes : Open_Lists.Vector;
   --  The prefixes whose values Get_Nonblocking is computing

   procedure Get_Nonblocking
     (Prefix : Optional_Tree; From : Region_Ptr; Value, Known : out Boolean)
   is
      Sym : constant Sym_Ptr := Strict_Ada.Name_Symbol (Prefix, From);
   begin
      Value := True;
      Known := Sym /= null;
      if not Known or else Open_Prefixes.Contains (Sym) then
         --  For "generic with procedure P; package G with Nonblocking =>
         --  P'Nonblocking" the value of P depends on that of G
         return;
      end if;
      Open_Prefixes.Append (Sym);
      if Sym.Kind = Type_Sym_Kind then
         Value := not Subtype_Allows_Blocking (Sym)
           or else Ada.Strings.Fixed.Tail
             (Lower (Subtree_Image (Prefix)), 5) = "@base";
      elsif Op_Of (Sym) /= null then
         Value := Is_Unknown_Formal (Op_Of (Sym))
           or else not Allows_Blocking (Op_Of (Sym));
      elsif Sym.Kind = Module_Sym_Kind and then Sym.Nested_Region /= null then
         Value := not Region_Allows_Blocking (Sym.Nested_Region);
      else
         Known := False;
      end if;
      Open_Prefixes.Delete_Last;
   exception
      when others =>
         Open_Prefixes.Clear;
         raise;
   end Get_Nonblocking;

   function Has_Task (Sym : Sym_Ptr; Depth : Natural := 0) return Boolean is
   --  Return True if an object of the type is or has a task
      Its_Type : constant Sym_Ptr :=
        (if Sym = null then null else Strict_Ada.Declared_Type (Sym));

      function Unit_Name (Name : String) return String is
      --  The type of a single task T is T@Unit
        (if Name'Length > 5
           and then Name (Name'Last - 4 .. Name'Last) = "@Unit"
         then Name (Name'First .. Name'Last - 5) else Name);
      Unit : Sym_Ptr;
   begin
      if Its_Type = null or else Its_Type.Enclosing_Region = null
        or else Depth > 20
      then
         return False;
      elsif Lookup_In_Region
        (Its_Type.Enclosing_Region, Strings.String_Lookup
           (Unit_Name (Sym_Name (Its_Type)) & "@New")) /= null
      then
         return True;
      elsif Strict_Ada.Is_Array (Its_Type) then
         return Has_Task
           (Strict_Ada.Find
              (Strict_Ada.Row_Type (Its_Type, 20), "Comp"), Depth + 1);
      elsif Strict_Ada.Is_Record (Its_Type) then
         Unit := Lookup_In_Region (Its_Type.Enclosing_Region, Its_Type.Str);
         while Unit /= null loop
            if Unit.Kind = Module_Sym_Kind and then Unit.Nested_Region /= null
            then
               for I in 1 .. Num_Symbols_In_Region (Unit.Nested_Region) loop
                  declare
                     Comp : constant Sym_Ptr :=
                       Nth_Symbol_In_Region (Unit.Nested_Region, I);
                  begin
                     if Is_Object (Comp) and then not Is_Hidden (Comp)
                       and then Tree_Ptr_Of (Comp.Definition).all
                         in Obj_Decl.Tree
                       and then Has_Task
                         (Strict_Ada.Symbol_Type (Comp), Depth + 1)
                     then
                        return True;
                     end if;
                  end;
               end loop;
            end if;
            Unit := Next_Homonym_In_Region (Unit);
         end loop;
      end if;
      return False;
   end Has_Task;

   function Callee_Name (Name : String) return String is
   --  An operation Op of a synchronized type T is T@Op@Op.  See Represented
   --  for the others.
      Pos : constant Natural :=
        Ada.Strings.Fixed.Index (Name, "@Op@", Ada.Strings.Backward);
      First : constant Positive :=
        (if Pos = 0 then Name'First else Pos + 4);
      Suffix : constant Natural := Ada.Strings.Fixed.Index
        (Name (First .. Name'Last), "@");
   begin
      return Name
        (First .. (if Suffix <= First then Name'Last else Suffix - 1));
   end Callee_Name;

   function Is_Unknown_Formal (Op_Sem : Operation_Sem_Ptr) return Boolean is
   --  Return True for a formal subprogram within the generic unit itself,
   --  without the aspect.  The actual subprogram decides.
     (Not_Null (Op_Sem.Definition)
      and then Op_Tree (Op_Sem).all in Operation.Tree
      and then Operation.Tree (Op_Tree (Op_Sem).all).Is_Generic_Formal
      and then not Operation.Tree (Op_Tree (Op_Sem).all).Is_Formal);

   ------------------------ Inclusion ------------------------

   function Allows_Everything (Set : Global_Set) return Boolean is
     (not Set.Is_Known
      or else (for some Element of Set.Items =>
                 Element.Kind = All_Variables and then Element.Updates));

   function Is_Prefix (Left, Right : Paths.Vector) return Boolean is
     (Left.Last_Index <= Right.Last_Index
      and then (for all I in 1 .. Left.Last_Index =>
                  Right (I).Is_Known and then Left (I) = Right (I)));

   function Contains (Set : Global_Set; Element : Item) return Boolean is
   --  Return True if Set identifies all variables that Element does, for an
   --  update if Element has one
     (for some Mine of Set.Items =>
        (Mine.Updates or else not Element.Updates)
        and then
          (case Mine.Kind is
              when All_Variables => True,
              when Synchronized_Variables =>
                 Element.Kind = Synchronized_Variables
                 or else (Element.Kind = One_Object
                          and then Is_Synchronized
                            (Element.Sym, Element.Path)),
              when One_Object =>
                 Element.Kind = One_Object
                 and then Same_Entity (Mine.Sym, Element.Sym)
                 and then Is_Prefix (Mine.Path, Element.Path),
              when One_Package =>
                 (Element.Kind = One_Package
                  and then Same_Entity (Mine.Sym, Element.Sym))
                 or else
                   (Element.Kind in One_Object | One_Package
                    and then Is_State_Of (Element.Sym, Mine.Sym))));

   function Path_Image (Path : Paths.Vector; First : Positive := 1)
     return String is
     (if First > Path.Last_Index then ""
      else
        (if Strings."/=" (Path (First).Name, Strings.Null_U_String)
         then "." & Strings.To_String (Path (First).Name)
         elsif Path (First).Is_Known
         then " (" & Path (First).Index'Image & ")"
         else " (...)") & Path_Image (Path, First + 1));

   function Image (Element : Item) return String is
     (case Element.Kind is
         when All_Variables => "all variables",
         when Synchronized_Variables => "synchronized variables",
         when One_Object =>
            Sym_Name (Element.Sym) & Path_Image (Element.Path),
         when One_Package => "the state of " & Sym_Name (Element.Sym));

   function Difference
     (Inner, Outer : Global_Set; Except : Operation_Sem_Ptr := null)
      return Item_Vectors.Vector is
   --  Return an element of Inner that Outer doesn't contain, if any.
   --  Leave out what is declared in Except.
   begin
      return Result : Item_Vectors.Vector do
         if not Allows_Everything (Outer) and then Inner.Is_Known then
            for Element of Inner.Items loop
               if not Contains (Outer, Element)
                 and then
                   (Except = null or else Element.Sym = null
                    or else not Is_Within (Element.Sym, Except))
               then
                  Result.Append (Element);
                  return;
               end if;
            end loop;
         end if;
      end return;
   end Difference;

   --------------------- Values that can be called ---------------------

   function Only_Declaration (First : Sym_Ptr) return Sym_Ptr is
   --  Return the only subprogram that First and its homonyms declare, or if
   --  there are several, the only one without parameters, else null.  A body
   --  does not count if the subprogram has been declared before it.

      function Num_Inputs (Sym : Sym_Ptr) return Natural is
        (Lists.Length
           (Operation.Tree (Op_Tree (Op_Of (Sym)).all).Operation_Inputs));

      function Is_Body_Of_Another (Sym : Sym_Ptr) return Boolean is
         Other : Sym_Ptr := First;
      begin
         if Op_Of (Sym).Spec_Sem /= null then
            return True;
         elsif not Op_Of (Sym).Is_Def then
            return False;
         end if;
         while Other /= null loop
            if Op_Of (Other) /= null and then not Op_Of (Other).Is_Def
              and then Num_Inputs (Other) = Num_Inputs (Sym)
            then
               return True;
            end if;
            Other := Next_Homonym_In_Region (Other);
         end loop;
         return False;
      end Is_Body_Of_Another;

      Next : Sym_Ptr := First;
      Any, Without_Params : Sym_Ptr;
      Num, Num_Without_Params : Natural := 0;
   begin
      while Next /= null loop
         if Op_Of (Next) = null
           or else Op_Tree (Op_Of (Next)).all not in Operation.Tree
         then
            return null;
         elsif not Is_Body_Of_Another (Next) then
            Any := Next;
            Num := Num + 1;
            if Num_Inputs (Next) = 0 then
               Without_Params := Next;
               Num_Without_Params := Num_Without_Params + 1;
            end if;
         end if;
         Next := Next_Homonym_In_Region (Next);
      end loop;
      return
        (if Num = 1 then Any
         elsif Num_Without_Params = 1 then Without_Params
         else null);
   end Only_Declaration;

   function Resolved_Sym (OT : Optional_Tree; From : Region_Ptr)
     return Sym_Ptr is
   --  Return the symbol that a name denotes, whether or not it has been
   --  resolved
      Sem : Sem_Ptr;
      Sym : Sym_Ptr;
   begin
      if Is_Null (OT) then
         return null;
      end if;
      if Sem_Info (OT) /= null then
         Sem := Underlying_Sem_Info (Resolved_Tree (OT));
         if Sem /= null and then Sem.all in Resolved_Operation_Info'Class
           and then Resolved_Op_Ptr (Sem).Op_Sem /= null
         then
            return Resolved_Op_Ptr (Sem).Op_Sem.Associated_Symbol;
         elsif Sem /= null and then Sem.Associated_Symbol /= null then
            return Sem.Associated_Symbol;
         end if;
      end if;
      if Tree_Ptr_Of (OT).all in
        Identifier.Tree | Selection.Tree | Qualified_Name.Tree
      then
         Sym := Strict_Ada.Name_Symbol (OT, From);
         if Sym /= null and then Sym.Kind = Operation_Sym_Kind
           and then Next_Homonym_In_Region (Sym) /= null
         then
            Sym := Only_Declaration (Sym);
         end if;
      end if;
      return Sym;
   end Resolved_Sym;

   procedure Check_Access_Value
     (Value : Optional_Tree; Target : Sym_Ptr; From : Region_Ptr)
   is
   --  Check that Value, which is converted to type Target, has a Global
   --  aspect that is covered by that of the type, if it is P'Access or the
   --  name of a subprogram
      Its_Type : constant Sym_Ptr := Subprogram_Type (Target);
      Outer : Global_Set;
      Name : Optional_Tree := Value;
      Op_Sem : Operation_Sem_Ptr;
   begin
      if Its_Type = null or else Is_Null (Value) then
         return;
      end if;
      Outer := Set_For_Type (Its_Type);
      if Allows_Everything (Outer) and then Type_Allows_Blocking (Its_Type)
      then
         return;
      end if;
      while Is_Call (Name, "access_to")
        or else Invocation.Is_Parenthesized_Expression (Name)
      loop
         Name := First_Operand (Name);
      end loop;
      Op_Sem := Op_Of (Resolved_Sym (Name, From));
      if Op_Sem = null then
         return;
      end if;
      if not Type_Allows_Blocking (Its_Type)
        and then Allows_Blocking (Op_Sem)
        and then not Is_Unknown_Formal (Op_Sem)
      then
         Report
           (Value, Callee_Name (Subtree_Image (Name))
            & " must be nonblocking, since type " & Sym_Name (Its_Type)
            & " is");
      end if;
      if Allows_Everything (Outer) then
         return;
      end if;
      declare
         Inner : constant Global_Set := Set_For (Op_Sem);
         Missing : constant Item_Vectors.Vector := Difference (Inner, Outer);
      begin
         if not Inner.Is_Known then
            Report
              (Value, "The Global aspect of " & Subtree_Image (Name)
               & " is Unspecified, but that of type " & Sym_Name (Its_Type)
               & " is not");
         elsif not Missing.Is_Empty then
            Report
              (Value, "The Global aspect of type " & Sym_Name (Its_Type)
               & " does not allow " & Subtree_Image (Name)
               & (if Missing (1).Updates then " to update " else " to read ")
               & Image (Missing (1)));
         end if;
      end;
   end Check_Access_Value;

   procedure Check_Conversion
     (Call : Optional_Tree; From : Region_Ptr)
   is
   --  Call might be the conversion of a value to an access-to-subprogram
   --  type.  Check that the type of the value has a Global aspect that is
   --  covered by that of the type.
      T : Invocation.Tree renames Invocation.Tree (Tree_Ptr_Of (Call).all);
      Target, Source : Sym_Ptr;
      Outer : Global_Set;
   begin
      if Lists.Length (T.Operands) /= 1 or else Is_Null (T.Prefix)
        or else Tree_Ptr_Of (T.Prefix).all not in
          Identifier.Tree | Selection.Tree | Qualified_Name.Tree
      then
         return;
      end if;
      Target := Subprogram_Type (Strict_Ada.Type_Symbol (T.Prefix, From));
      if Target = null then
         return;
      end if;
      Outer := Set_For_Type (Target);
      if Allows_Everything (Outer) and then Type_Allows_Blocking (Target) then
         return;
      end if;
      declare
         Value : constant Optional_Tree := Lists.Nth_Element (T.Operands, 1);
      begin
         if Is_Call (Value, "access_to") then
            Check_Access_Value (Value, Target, From);
            return;
         elsif Image (Value) = "null" then
            return;
         end if;
         Source := Subprogram_Type (Strict_Ada.Subtype_Of (Value, From));
         if Source = null then
            if Op_Of (Resolved_Sym (Value, From)) = null then
               Report
                 (Call, "The operand of a conversion to type "
                  & Sym_Name (Target) & " must be of a named type, because of "
                  & (if Allows_Everything (Outer) then "its Nonblocking aspect"
                     else "its Global aspect"));
            end if;
            return;
         end if;
         if Type_Allows_Blocking (Source)
           and then not Type_Allows_Blocking (Target)
         then
            Report
              (Call, "Type " & Sym_Name (Source) & " must be nonblocking, since "
               & "type " & Sym_Name (Target) & " is");
         end if;
         if Allows_Everything (Outer) then
            return;
         end if;
         declare
            Inner : constant Global_Set := Set_For_Type (Source);
         begin
            if not Inner.Is_Known
              or else not Difference (Inner, Outer).Is_Empty
            then
               Report
                 (Call, "The Global aspect of type " & Sym_Name (Source)
                  & " is not covered by that of type " & Sym_Name (Target));
            end if;
         end;
      end;
   end Check_Conversion;

   ---------------------------- Bodies ----------------------------

   ------------------- Conflict checks (RM 9.10.1) -------------------

   function Position_Key (Pos : Source_Positions.Source_Position)
     return String is (Pos.File'Image & Pos.Line'Image & Pos.Col'Image);

   type Construct_Policy is record
      Start    : Source_Positions.Source_Position :=
        Source_Positions.Null_Source_Position;
      Iterable : Source_Positions.Source_Position :=
        Source_Positions.Null_Source_Position;
      --  Where V is in "for X of V loop".  V is evaluated once, but the loop
      --  might have been translated so that it is used in the body.
      Checks   : Conflict_Checks := No_Conflicts;
   end record;

   package Policy_Maps is new Ada.Containers.Indefinite_Hashed_Maps
     (String, Construct_Policy, Ada.Strings.Hash, "=");
   Policies : Policy_Maps.Map;

   type Thread_Reference is record
      Element : Item;
      Where   : Optional_Tree;
      Thread  : Positive;
      --  Which of the branches of a parallel block it is in
   end record;
   package Reference_Vectors is new Ada.Containers.Vectors
     (Positive, Thread_Reference);

   type Construct_Kind is
     (Parallel_Block, Parallel_Loop, Task_Body, Task_Type_Body);

   type Construct_Info;
   type Construct_Ptr is access all Construct_Info;
   type Construct_Info is limited record
      Policy     : Construct_Policy;
      Kind       : Construct_Kind := Parallel_Block;
      Iterators  : Lists.List := Lists.Empty_List;
      Thread     : Positive := 1;
      Outer      : Construct_Ptr := null;
      --  The construct around this one
      References : Reference_Vectors.Vector;
      --  The references so far to variables that are global to the construct
      Can_Signal : Boolean := False;
      --  True if a call has been found with which a task might signal another
      --  one, or be signaled (RM 9.10)
   end record;
   --  A parallel construct or a task body

   type Context is record
      Op_Sem : Operation_Sem_Ptr;
      --  What is being checked, or null for the initial value of an object
      Is_Nonblocking : Boolean := False;
      --  True in a nonblocking region (RM 9.5)
      Is_Parallel : Boolean := False;
      --  True in a parallel construct, which is such a region
      Construct : Construct_Ptr := null;
      --  The innermost parallel construct
      Is_Exempt : Boolean := False;
      --  True for an operand of a subprogram with the aspect Parallel_Calls
      Is_Element_Read : Boolean := False;
      --  True for an access value that is only used to read what it designates
      Set    : Global_Set;
      From   : Region_Ptr;
      Where  : Optional_Tree := Null_Optional_Tree;
      --  If not null, then errors are reported here
   end record;

   function Is_Checked (C : Context) return Boolean is
     (C.Op_Sem /= null or else C.Is_Nonblocking);

   function With_Place (C : Context; Where : Optional_Tree) return Context is
   begin
      return Result : Context := C do
         Result.Where := Where;
      end return;
   end With_Place;

   procedure Complain (C : Context; Where : Optional_Tree; Message : String) is
   begin
      Report ((if Not_Null (C.Where) then C.Where else Where), Message);
   end Complain;

   function Entity_Name (Op_Sem : Operation_Sem_Ptr) return String is
   --  The name of a hidden operation ends with that of the operation in the
   --  source, or starts with that of the task
      Name : constant String := Sym_Name (Op_Sem.Associated_Symbol);
   begin
      for I in reverse Name'Range loop
         if Name (I) = '@' then
            return
              (if Name (I + 1 .. Name'Last) = "Body"
               then Name (Name'First .. I - 1)
               else Name (I + 1 .. Name'Last));
         end if;
      end loop;
      return Name;
   end Entity_Name;

   function Entity_Name (C : Context) return String is
     (Entity_Name (C.Op_Sem));

   function Reason (C : Context) return String is
     (if C.Is_Parallel then "in a parallel construct"
      elsif C.Op_Sem = null then "in a nonblocking package or type"
      else "in " & Entity_Name (C) & ", which is nonblocking");
   --  Tell where C is, which is a nonblocking region

   procedure Check_Blocking
     (Callee : Operation_Sem_Ptr; C : Context; Where, Name : Optional_Tree)
   is
   --  Check that a call of Callee is allowed in a nonblocking region
      Next : Operation_Sem_Ptr := Callee;
   begin
      if not C.Is_Nonblocking or else Callee = null
        or else not Allows_Blocking (Callee)
      then
         return;
      end if;
      for I in 1 .. 20 loop
         exit when Next_Equivalent (Declaration (Next)) = null;
         Next := Next_Equivalent (Declaration (Next));
      end loop;
      Next := Declaration (Next);
      declare
         Op : constant String :=
           (if Next.Associated_Symbol /= null
              and then Is_Blocking_Primitive (Next.Associated_Symbol)
            then Lower (Sym_Name (Next.Associated_Symbol)) else "");
      begin
         if Op = "" then
            Complain
              (C, Where, "This call of "
               & Callee_Name (Subtree_Image (Name, Use_Short_Form => True))
               & " might block, so it is not allowed " & Reason (C)
               & (if C.Is_Parallel and then not Is_Entry (Next)
                  then ", unless it has the aspect Nonblocking" else ""));
         else
            Complain
              (C, Where,
               (if Op = "delay_for" then "A delay statement"
                elsif Op = "abort_task" then "An abort statement"
                elsif Op in "accept_one" | "accept_call"
                then "An accept statement" else "A select statement")
               & " is not allowed " & Reason (C));
         end if;
      end;
   end Check_Blocking;

   procedure Check_No_Task (Of_Type : Sym_Ptr; C : Context;
     Where : Optional_Tree) is
   --  Check that a nonblocking region doesn't create a task
   begin
      if C.Is_Nonblocking and then Has_Task (Of_Type) then
         Complain
           (C, Where, "A task can't be created " & Reason (C));
      end if;
   end Check_No_Task;

   function Not_Exempt (C : Context) return Context is
   begin
      return Result : Context := C do
         Result.Is_Exempt := False;
      end return;
   end Not_Exempt;

   procedure Set_Policy
     (Pos, Start, Iterable : Source_Positions.Source_Position;
      Checks : Conflict_Checks) is
   begin
      Policies.Include (Position_Key (Pos), (Start, Iterable, Checks));
   end Set_Policy;

   function Policy_Of (OT : Optional_Tree) return Construct_Policy is
      Key : constant String := Position_Key (Find_Source_Pos (OT));
   begin
      return
        (if Policies.Contains (Key) then Policies (Key)
         else (others => <>));
   end Policy_Of;

   function Is_Global (Sym : Sym_Ptr; To : Construct_Info) return Boolean is
   --  Return True if Sym, which is visible in the construct, is declared
   --  outside of it, and therefore before it or in another file
      use type Source_Positions.Line_Number;
      use type Source_Positions.Column_Number;
      use type Strings.U_String_Index;
      Pos : constant Source_Positions.Source_Position :=
        Find_Source_Pos (Sym.Definition);
      Start : Source_Positions.Source_Position renames To.Policy.Start;
   begin
      return Pos.File /= Start.File or else Pos.Line < Start.Line
        or else (Pos.Line = Start.Line and then Pos.Col < Start.Col);
   end Is_Global;

   function Is_Declared_Variable (Sym : Sym_Ptr) return Boolean is
     (if Tree_Ptr_Of (Sym.Definition).all in Param_Decl.Tree
      then Param_Decl.Param_Is_Var
        (Param_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Kind)
      else Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Is_Var);

   procedure Note_Reference
     (Element : Item; C : Context; Where : Optional_Tree)
   is
   --  Keep the reference, if it is to a variable that is global to the
   --  parallel constructs around it
      Next : Construct_Ptr := C.Construct;
   begin
      if C.Is_Exempt or else Next = null or else Is_Hidden (Element.Sym)
        or else not Is_Declared_Variable (Element.Sym)
      then
         return;
      end if;
      while Next /= null loop
         if Next.Policy.Checks /= No_Conflicts
           and then Is_Global (Element.Sym, Next.all)
           and then Position_Key (Find_Source_Pos (Where)) /=
             Position_Key (Next.Policy.Iterable)
         then
            Next.References.Append
              ((Element, (if Not_Null (C.Where) then C.Where else Where),
                Next.Thread));
         end if;
         Next := Next.Outer;
      end loop;
   end Note_Reference;

   function Has_Loop_Param (Path : Paths.Vector; Construct : Construct_Info)
     return Boolean is
   --  Return True if an index in the path is the parameter of the loop
     (for some Element of Path =>
        Element.Index_Sym /= null
        and then Not_Null (Element.Index_Sym.Definition)
        and then
          (for some I in 1 .. Lists.Length (Construct.Iterators) =>
             Tree_Ptr_Of (Element.Index_Sym.Definition) =
               Tree_Ptr_Of (Lists.Nth_Element (Construct.Iterators, I))));

   function Same_Object
     (Left, Right : Item; Construct : Construct_Info) return Boolean
   is
   --  Return True if Left and Right are known to denote the same object, or
   --  one of them a part of the other, in different threads of the construct
   --  (RM 6.4.1)

      function Same_Element (Left, Right : Path_Element) return Boolean is
        (if Left.Index_Sym /= null
         then Right.Index_Sym /= null
           and then Is_Object (Left.Index_Sym)
           and then Is_Global (Left.Index_Sym, Construct)
           and then not Is_Declared_Variable (Left.Index_Sym)
           and then Same_Entity (Left.Index_Sym, Right.Index_Sym)
         else Left.Is_Known and then Right.Is_Known
           and then Left.Index = Right.Index
           and then Strings."=" (Left.Name, Right.Name));
   begin
      return Same_Entity (Left.Sym, Right.Sym)
        and then
          (for all I in 1 .. Integer'Min
             (Left.Path.Last_Index, Right.Path.Last_Index) =>
               Same_Element (Left.Path (I), Right.Path (I)));
   end Same_Object;

   procedure Check_Conflicts (Construct : Construct_Info) is
   --  Check the references in a parallel construct that is complete
      References : Reference_Vectors.Vector renames Construct.References;

      function Is_Synchronized (R : Thread_Reference) return Boolean is
        (Is_Synchronized (R.Element.Sym, R.Element.Path));

      function Is_Protected_By (Left, Right : Thread_Reference; By : Item)
        return Boolean is
      --  Return True if the threads of Left and Right both refer to the
      --  synchronized object By, and update it if they update the object
        ((for some R of References =>
            R.Thread = Left.Thread
              and then (R.Element.Updates or else not Left.Element.Updates)
              and then Same_Object (R.Element, By, Construct))
         and then
           (for some R of References =>
              R.Thread = Right.Thread
                and then (R.Element.Updates or else not Right.Element.Updates)
                and then Same_Object (R.Element, By, Construct)));

      function Conflict (Left, Right : Thread_Reference) return Boolean is
        ((Left.Element.Updates or else Right.Element.Updates)
         and then Same_Object (Left.Element, Right.Element, Construct)
         and then not Is_Synchronized (Left)
         and then not Is_Synchronized (Right)
         and then not
           (Has_Aspect (Left.Element.Sym.Definition, "volatile")
            and then
              (for some R of References =>
                 Is_Synchronized (R)
                   and then Is_Protected_By (Left, Right, R.Element))));

      function Is_Shared (R : Thread_Reference) return Boolean is
        (not Is_Synchronized (R)
         and then not Has_Loop_Param (R.Element.Path, Construct));
   begin
      for I in 1 .. References.Last_Index loop
         declare
            R : Thread_Reference renames References (I);
            How : constant String :=
              (if R.Element.Updates then " is updated" else " is read");
         begin
            if Construct.Policy.Checks = All_Conflicts then
               if Is_Shared (R) then
                  Report
                    (R.Where, Image (R.Element) & How
                     & (if Construct.Kind >= Task_Body then " in a task body"
                        else " in a parallel construct")
                     & ", but it is declared outside of it and is not "
                     & "synchronized; pragma Conflict_Check_Policy can allow "
                     & "that");
               end if;
            elsif Construct.Kind in Parallel_Loop | Task_Type_Body then
               if R.Element.Updates and then Conflict (R, R) then
                  Report
                    (R.Where, Image (R.Element) & How
                     & (if Construct.Kind = Parallel_Loop
                        then " in each iteration of a parallel loop"
                        else " in each task of this type")
                     & ", but it is not synchronized");
               end if;
            else
               for J in 1 .. I - 1 loop
                  if References (J).Thread /= R.Thread
                    and then Conflict (References (J), R)
                  then
                     Report
                       (R.Where, Image (R.Element) & How
                        & " here, and it"
                        & (if References (J).Element.Updates
                           then " is updated" else " is read")
                        & (if Construct.Kind >= Task_Body then " in another task"
                           else " in another branch of the parallel block")
                        & ", at line"
                        & Find_Source_Pos (References (J).Where).Line'Image
                        & ", but it is not synchronized");
                     exit;
                  end if;
               end loop;
            end if;
         end;
      end loop;
   end Check_Conflicts;

   type Task_Info is record
      Pos        : Source_Positions.Source_Position;
      Region     : Region_Ptr;
      References : Reference_Vectors.Vector;
   end record;
   package Task_Vectors is new Ada.Containers.Vectors (Positive, Task_Info);
   Tasks : Task_Vectors.Vector;
   --  The bodies that have been checked with Known_Tasking_Conflict_Checks,
   --  except for those that might signal

   procedure Check_Task (Construct : Construct_Info; Op_Sem : Operation_Sem_Ptr)
   is
   --  Check the references in the body of a task, which is Op_Sem
      use type Source_Positions.Source_Position;
      Region : constant Region_Ptr :=
        Op_Sem.Associated_Symbol.Enclosing_Region;
      Name   : constant String := Entity_Name (Op_Sem);
      Object : constant Sym_Ptr :=
        Lookup_In_Region (Region, Strings.String_Lookup (Name));
      Pos    : Source_Positions.Source_Position renames Construct.Policy.Start;
      Both   : Construct_Info :=
        (Policy => Construct.Policy, Kind => Task_Body, others => <>);
      Mine   : Reference_Vectors.Vector := Construct.References;

      procedure Compare (With_References : Reference_Vectors.Vector) is
      begin
         Both.References := With_References;
         Both.References.Append (Mine);
         Check_Conflicts (Both);
      end Compare;
   begin
      if Construct.Policy.Checks = All_Conflicts then
         Check_Conflicts (Construct);
         return;
      elsif Construct.Can_Signal then
         return;
      end if;
      if not Is_Object (Object) then
         --  There might be several tasks of this type
         Both.Kind := Task_Type_Body;
         Both.References := Mine;
         Check_Conflicts (Both);
         Both.Kind := Task_Body;
      end if;
      for R of Mine loop
         R.Thread := 2;
      end loop;
      for Other of Tasks loop
         if Other.Region = Region and then Other.Pos /= Pos then
            Compare (Other.References);
         end if;
      end loop;
      Tasks.Append ((Pos, Region, Construct.References));
   end Check_Task;

   procedure Note_Call (Callee : Operation_Sem_Ptr; C : Context) is
   --  Note whether a task might signal another one with the call
      Next : Construct_Ptr := C.Construct;
   begin
      if Next = null or else Callee = null
        or else
          (not Allows_Blocking (Callee)
           and then
             (Callee.Associated_Symbol = null
              or else not Is_Unit_Operation (Callee.Associated_Symbol)))
      then
         return;
      end if;
      while Next /= null loop
         Next.Can_Signal := True;
         Next := Next.Outer;
      end loop;
   end Note_Call;

   procedure Walk (OT : Optional_Tree; C : Context; Updates : Boolean := False);
   --  Check the references in OT.  Updates says whether the object that OT
   --  denotes, if it does, might be updated.

   function Has_Parallel_Calls (Op_Sem : Operation_Sem_Ptr) return Boolean;
   --  Return True if the aspect is True for the subprogram

   procedure Walk_List (List : Lists.List; C : Context) is
   begin
      for I in 1 .. Lists.Length (List) loop
         Walk (Lists.Nth_Element (List, I), C);
      end loop;
   end Walk_List;

   function Is_Array_Element (T : Invocation.Tree) return Boolean is
   --  Return True for A (I), which might have been resolved to a call of an
   --  indexing operation
      Sem : constant Sem_Ptr :=
        (if T.Sem_Info = null then null
         else Underlying_Sem_Info (Sem_Ptr (T.Sem_Info)));
   begin
      if Lists.Is_Empty (T.Operands) then
         return False;
      elsif Sem /= null and then Sem.all in Call_Semantic_Info'Class
        and then Call_Sem_Ptr (Sem).Op_Sem /= null
        and then Call_Sem_Ptr (Sem).Op_Sem.Associated_Symbol /= null
      then
         return Lists.Length (T.Operands) >= 2
           and then
             (Strings."="
                (Call_Sem_Ptr (Sem).Op_Sem.Associated_Symbol.Str,
                 Static.Indexing_Op_Str)
              or else Strings."="
                (Call_Sem_Ptr (Sem).Op_Sem.Associated_Symbol.Str,
                 Static.Var_Indexing_Op_Str));
      else
         return T.Kind = Invocation.Container_Indexing
           and then Not_Null (T.Prefix);
      end if;
   end Is_Array_Element;

   function Hidden_Loop_Param (Index : Optional_Tree; From : Region_Ptr)
     return Sym_Ptr is
   --  Return the parameter K@ that Strict_Ada uses in the index when it
   --  expands "for X of A", or null.  Each value of it is another component.
      Result : Sym_Ptr;
   begin
      if Is_Null (Index) then
         return null;
      elsif Tree_Ptr_Of (Index).all in Identifier.Tree then
         return (if Image (Index) = "K@" then Resolved_Sym (Index, From)
                 else null);
      end if;
      for I in 1 .. Num_Operands (Tree_Ptr_Of (Index).all) loop
         Result := Hidden_Loop_Param
           (Nth_Operand (Tree_Ptr_Of (Index).all, I), From);
         exit when Result /= null;
      end loop;
      return Result;
   end Hidden_Loop_Param;

   procedure Find_Object
     (Name : Optional_Tree; C : Context; Result : in out Item;
      Found : out Boolean; Depth : Natural := 0)
   is
   --  Set Sym and Path of Result if Name denotes an object, or a component of
   --  one, without a dereference.  Check the references in what remains, such
   --  as the value of an index.
      OT : constant Optional_Tree := Resolved_Tree (Name);
      Sym : Sym_Ptr;
   begin
      Found := False;
      if Is_Null (OT) or else Depth > 50 then
         return;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
      begin
         if T in Identifier.Tree | Selection.Tree | Qualified_Name.Tree then
            if T not in Selection.Tree
              or else T.Sem_Info = null
              or else T.Sem_Info.all not in Selection_Semantic_Info'Class
            then
               Sym := Resolved_Sym (OT, C.From);
            end if;
            if Is_Object (Sym) then
               if Not_Null (Renamed_Object (Sym)) then
                  declare
                     Inner : Context := C;
                  begin
                     if C.Construct /= null
                       and then Is_Global (Sym, C.Construct.all)
                     then
                        --  The name of the object has been evaluated there
                        Inner.Construct := null;
                     end if;
                     Find_Object
                       (Renamed_Object (Sym), Inner, Result, Found, Depth + 1);
                  end;
               else
                  Result.Kind := One_Object;
                  Result.Sym := Sym;
                  Found := True;
               end if;
               return;
            end if;
         end if;
         if T in Selection.Tree then
            Find_Object
              (Selection.Tree (T).Prefix, C, Result, Found, Depth + 1);
            if Found then
               if Resolved_Type (Selection.Tree (T).Prefix) /= null
                 and then Static.Is_Access_Type
                   (Resolved_Type (Selection.Tree (T).Prefix))
               then
                  --  What is designated is ignored, but not the access value
                  Result.Updates := False;
               else
                  Result.Path.Append
                    (Path_Element'
                       (Name   => (if Is_Id (Selection.Tree (T).Selector)
                                   then Identifier.Tree (Tree_Ptr_Of
                                     (Selection.Tree (T).Selector).all).Str
                                   else Strings.Null_U_String),
                        others => <>));
               end if;
            end if;
         elsif T in Invocation.Tree
           and then Is_Array_Element (Invocation.Tree (T))
         then
            declare
               Operands : constant Lists.List :=
                 Invocation.Tree (T).Operands;
               Has_Prefix : constant Boolean :=
                 Not_Null (Invocation.Tree (T).Prefix)
                 and then Lists.Length (Operands) >= 1
                 and then Invocation.Tree (T).Kind =
                   Invocation.Container_Indexing;
               First : constant Optional_Tree :=
                 (if Has_Prefix then Invocation.Tree (T).Prefix
                  else Lists.Nth_Element (Operands, 1));
            begin
               Find_Object (First, C, Result, Found, Depth + 1);
               for I in (if Has_Prefix then 1 else 2) ..
                 Lists.Length (Operands)
               loop
                  declare
                     Index : constant Optional_Tree :=
                       Lists.Nth_Element (Operands, I);
                     Element : Path_Element;
                  begin
                     Walk (Index, Not_Exempt (C));
                     Strict_Ada.Evaluate
                       (Index, C.From, Element.Index, Element.Is_Known);
                     if not Element.Is_Known then
                        Element.Index := 0;
                        Element.Index_Sym := Hidden_Loop_Param (Index, C.From);
                        if Element.Index_Sym = null then
                           Element.Index_Sym := Resolved_Sym (Index, C.From);
                        end if;
                     end if;
                     Result.Path.Append (Element);
                  end;
               end loop;
            end;
         end if;
      end;
   end Find_Object;

   procedure Check_Reference
     (Element : Item; C : Context; Where : Optional_Tree)
   is
   --  Check that the reference to a variable is allowed
      Is_Read_Only : Item := Element;
   begin
      if C.Op_Sem = null or else Allows_Everything (C.Set)
        or else Is_Hidden (Element.Sym)
        or else not Is_Variable (Element.Sym)
        or else Is_Within (Element.Sym, C.Op_Sem)
        or else Contains (C.Set, Element)
      then
         return;
      end if;
      Is_Read_Only.Updates := False;
      Complain
        (C, Where,
         Image (Element) & (if Element.Updates then " is updated" else
           " is read") & " here, but the Global aspect of " & Entity_Name (C)
         & (if Element.Updates and then Contains (C.Set, Is_Read_Only)
            then " identifies it with mode ""in"""
            else " does not identify it"));
   end Check_Reference;

   procedure Check_Effects
     (Effects : Global_Set; C : Context; Where, Name : Optional_Tree)
   is
   --  Check the possible effects of a call of Name
      Missing : constant Item_Vectors.Vector :=
        Difference (Effects, C.Set, Except => C.Op_Sem);
   begin
      if C.Op_Sem /= null and then not Missing.Is_Empty then
         Complain
           (C, Where,
            "This call of "
            & Callee_Name (Subtree_Image (Name, Use_Short_Form => True))
            & " might "
            & (if Missing (1).Updates then "update " else "read ")
            & Image (Missing (1)) & ", which the Global aspect of "
            & Entity_Name (C) & " does not allow");
      end if;
   end Check_Effects;

   function Is_Updated_Through
     (Callee : Operation_Sem_Ptr; Param : Optional_Tree) return Boolean
   is
   --  Return True if the Global aspect of Callee, or of what it renames, says
   --  that the state associated with the parameter is updated: "overriding in
   --  out File"
      Next : Operation_Sem_Ptr := Callee;
      Value : Optional_Tree;
   begin
      if Is_Null (Param) or else Tree_Ptr_Of (Param).all not in Param_Decl.Tree
      then
         return False;
      end if;
      for I in 1 .. 20 loop
         exit when Next = null;
         Next := Declaration (Next);
         if Next_Equivalent (Next) = null then
            Next := Represented (Next);
         end if;
         Value := Own_Aspect (Next);
         if Not_Null (Value) then
            return not Is_Unspecified (Value) and then Image (Value) /= "null"
              and then Overrides_Mode
                (Value, Lower (Image
                   (Param_Decl.Tree (Tree_Ptr_Of (Param).all).Name)));
         end if;
         Next := Next_Equivalent (Next);
      end loop;
      return False;
   end Is_Updated_Through;

   function Uses_Formal (Callee : Operation_Sem_Ptr; Name : String)
     return Boolean is
   --  Return True if Callee can use the generic formal subprogram with the
   --  given name.  See Use_Formal in RM H.7.1.
      Value : constant Optional_Tree := Aspect_Value
        (Aspects_Of (Declaration (Callee)), "use_formal");
   begin
      if Is_Null (Value) or else Image (Value) = "all@" then
         return True;
      elsif Tree_Ptr_Of (Value).all in Invocation.Tree then
         declare
            Names : constant Lists.List :=
              Invocation.Tree (Tree_Ptr_Of (Value).all).Operands;
         begin
            return (for some I in 1 .. Lists.Length (Names) =>
              Unquoted (Image (Lists.Nth_Element (Names, I))) = Name);
         end;
      else
         return Unquoted (Image (Value)) = Name;
      end if;
   end Uses_Formal;

   procedure Check_Actuals
     (Callee : Operation_Sem_Ptr; C : Context; Where, Name : Optional_Tree)
   is
   --  If Callee belongs to an instance of a generic unit, then check the
   --  effects of the actual subprograms
      Region : Region_Ptr :=
        (if Callee.Associated_Symbol = null then null
         else Callee.Associated_Symbol.Enclosing_Region);
   begin
      if Is_Iterator_Primitive (Declaration (Callee)) then
         return;
      end if;
      while Region /= null
        and then (Region.Kind = Module_Region_Kind
                  or else Local_Package (Region) /= null)
      loop
         if C.Op_Sem = null or else C.Op_Sem.Associated_Symbol = null
           or else not Region_Encloses_Region
             (Region, C.Op_Sem.Associated_Symbol.Enclosing_Region)
         then
            for I in 1 .. Num_Symbols_In_Region (Region) loop
               declare
                  Formal : constant Operation_Sem_Ptr :=
                    Op_Of (Nth_Symbol_In_Region (Region, I));
               begin
                  if Formal /= null and then Not_Null (Formal.Definition)
                    and then Op_Tree (Formal).all in Operation.Tree
                    and then Operation.Tree (Op_Tree (Formal).all).Is_Formal
                    and then Formal.Equiv_To /= null
                    and then Uses_Formal
                      (Callee,
                       Unquoted (Sym_Name (Formal.Associated_Symbol)))
                  then
                     Check_Effects
                       (Set_For (Formal.Equiv_To), C, Where, Name);
                     Check_Blocking (Formal.Equiv_To, C, Where, Name);
                  end if;
               end;
            end loop;
         end if;
         Region := Region.Enclosing_Region;
      end loop;
   end Check_Actuals;

   function Formal_Type (Callee : Operation_Sem_Ptr; Param : Optional_Tree)
     return Sym_Ptr is
     (if Is_Null (Param) or else Tree_Ptr_Of (Param).all not in Param_Decl.Tree
        or else Region_Of (Callee) = null
      then null
      else Strict_Ada.Type_Symbol
        (Param_Decl.Tree (Tree_Ptr_Of (Param).all).Param_Type,
         Region_Of (Callee)));

   function Is_Subprogram_Param (Param : Optional_Tree) return Boolean is
   --  Return True if the parameter is of an anonymous access-to-subprogram
   --  type
   begin
      if Is_Null (Param) or else Tree_Ptr_Of (Param).all not in Param_Decl.Tree
      then
         return False;
      end if;
      declare
         Mark : constant Optional_Tree := Qualifier.Unqualified_Tree
           (Param_Decl.Tree (Tree_Ptr_Of (Param).all).Param_Type);
      begin
         return Not_Null (Mark)
           and then Tree_Ptr_Of (Mark).all in Operation.Tree;
      end;
   end Is_Subprogram_Param;

   function Is_Default
     (Actual, Call : Optional_Tree; Callee : Operation_Sem_Ptr) return Boolean
   is
   --  Return True if Actual is the default value of a parameter of Callee.
   --  Its position is that in the declaration or the body, perhaps in another
   --  file.
      use type Source_Positions.Source_Position;
      use type Strings.U_String_Index;
      Pos : constant Source_Positions.Source_Position :=
        Find_Source_Pos (Actual);

      function Has_Default (Op_Sem : Operation_Sem_Ptr) return Boolean is
         Inputs : Lists.List;
      begin
         if Op_Sem = null or else Is_Null (Op_Sem.Definition)
           or else Op_Tree (Op_Sem).all not in Operation.Tree
         then
            return False;
         end if;
         Inputs := Operation.Tree (Op_Tree (Op_Sem).all).Operation_Inputs;
         return (for some I in 1 .. Lists.Length (Inputs) =>
           Tree_Ptr_Of (Lists.Nth_Element (Inputs, I)).all in Param_Decl.Tree
             and then Not_Null (Param_Decl.Tree (Tree_Ptr_Of
               (Lists.Nth_Element (Inputs, I)).all).Param_Default)
             and then Pos = Find_Source_Pos (Param_Decl.Tree (Tree_Ptr_Of
               (Lists.Nth_Element (Inputs, I)).all).Param_Default));
      end Has_Default;
   begin
      return Not_Null (Actual)
        and then (Pos.File /= Find_Source_Pos (Call).File
                  or else Has_Default (Callee)
                  or else (Callee /= null
                           and then Has_Default (Declaration (Callee))));
   end Is_Default;

   procedure Walk_Call
     (Call : Optional_Tree; T : Invocation.Tree; Callee : Operation_Sem_Ptr;
      Is_Dispatching : Boolean; C : Context)
   is
   --  Check the effects of a call and of the evaluation of its parameters
      Decl : constant Operation_Sem_Ptr :=
        (if Callee = null then null else Declaration (Callee));
      Inputs : Lists.List;
      Is_Param_Call : Boolean := False;
      Next : Operation_Sem_Ptr := Callee;
      Target : Sym_Ptr;
      Name : constant Optional_Tree :=
        (if Is_Null (T.Prefix) then Call else T.Prefix);
      Is_Parallel_Call : constant Boolean :=
        C.Construct /= null and then Callee /= null
        and then Has_Parallel_Calls (Callee);

      function Is_Composite (Sym : Sym_Ptr) return Boolean is
        (Sym /= null
         and then
           (Strict_Ada.Is_Record (Strict_Ada.Declared_Type (Sym))
            or else Strict_Ada.Is_Array (Strict_Ada.Declared_Type (Sym))
            or else Is_Unit_Type (Strict_Ada.Declared_Type (Sym))));

      function Is_Reading_Element return Boolean is
      --  Return True for C (I) if C has the aspect Variable_Indexing and the
      --  element is only read.  The function for constants would do.
        (C.Is_Element_Read and then Callee /= null
         and then Callee.Associated_Symbol /= null
         and then not Lists.Is_Empty (Inputs)
         and then Formal_Type (Callee, Lists.Nth_Element (Inputs, 1)) /= null
         and then Lower (Strict_Ada.Aspect_Name
           (Formal_Type (Callee, Lists.Nth_Element (Inputs, 1)),
            "Variable_Indexing")) =
              Lower (Sym_Name (Callee.Associated_Symbol)));
   begin
      Note_Call (Callee, C);
      if Decl /= null and then Not_Null (Decl.Definition)
        and then Op_Tree (Decl).all in Operation.Tree
      then
         Inputs := Operation.Tree (Op_Tree (Decl).all).Operation_Inputs;
         if Not_Null (Decl.Target_Value)
           or else (Is_Object (Callee.Associated_Symbol)
                    and then Tree_Ptr_Of
                      (Callee.Associated_Symbol.Definition).all
                        in Param_Decl.Tree)
         then
            --  A call through an access value.  Target_Value is not set for a
            --  parameter; its symbol is that of the callee.
            Target := Subprogram_Type
              (if Not_Null (Decl.Target_Value)
               then Strict_Ada.Subtype_Of (Decl.Target_Value, C.From)
               else Strict_Ada.Symbol_Type (Callee.Associated_Symbol));
            if Target /= null then
               Check_Effects (Set_For_Type (Target), C, Call, Name);
               if C.Is_Nonblocking and then Type_Allows_Blocking (Target) then
                  Complain
                    (C, Call, "A call through a value of type "
                     & Sym_Name (Target)
                     & " might block, so it is not allowed " & Reason (C)
                     & (if C.Is_Parallel
                        then ", unless the type has the aspect Nonblocking"
                        else ""));
               end if;
            end if;
            Is_Param_Call := True;
         elsif Operation.Tree (Op_Tree (Decl).all).Is_Generic_Formal then
            Is_Param_Call := True;
         end if;
         if not Is_Param_Call and then Is_Checked (C) then
            Check_Effects
              (Set_For (Decl, Class_Wide => Is_Dispatching), C, Call, Name);
            Check_Blocking (Callee, C, Call, Name);
            for I in 1 .. 20 loop
               exit when Next = null;
               Check_Actuals (Declaration (Next), C, Call, Name);
               Next := Next_Equivalent (Declaration (Next));
            end loop;
         end if;
      end if;

      for I in 1 .. Lists.Length (T.Operands) loop
         declare
            Actual : Optional_Tree := Lists.Nth_Element (T.Operands, I);
            Formal : Optional_Tree :=
              (if I <= Lists.Length (Inputs)
               then Lists.Nth_Element (Inputs, I) else Null_Optional_Tree);
            Op_Sem : Operation_Sem_Ptr;
         begin
            if Not_Null (Actual)
              and then Tree_Ptr_Of (Actual).all in Reference.Tree
            then
               --  Name => Value
               for J in 1 .. Lists.Length (Inputs) loop
                  if Tree_Ptr_Of (Lists.Nth_Element (Inputs, J)).all
                    in Param_Decl.Tree
                    and then Lower (Image (Param_Decl.Tree (Tree_Ptr_Of
                      (Lists.Nth_Element (Inputs, J)).all).Name)) =
                        Lower (Image (Reference.Tree
                          (Tree_Ptr_Of (Actual).all).Key))
                  then
                     Formal := Lists.Nth_Element (Inputs, J);
                  end if;
               end loop;
               Actual := Reference.Tree (Tree_Ptr_Of (Actual).all).Referent;
            end if;
            if Is_Subprogram_Param (Formal) then
               Op_Sem := Op_Of (Resolved_Sym
                 ((if Is_Call (Actual, "access_to")
                   then First_Operand (Actual) else Actual), C.From));
               if Op_Sem /= null and then Is_Checked (C)
                 and then Op_Sem.Associated_Symbol /= null
                 and then not Is_Hidden (Op_Sem.Associated_Symbol)
               then
                  Check_Effects (Set_For (Op_Sem), C, Call, Actual);
                  Check_Blocking (Op_Sem, C, Call, Actual);
               end if;
            elsif Callee /= null then
               Check_Access_Value
                 (Actual, Formal_Type (Callee, Formal), C.From);
            end if;
            declare
               Inner : Context :=
                 (if Is_Null (C.Where)
                    and then Is_Default (Actual, Call, Callee)
                  then With_Place (C, Call) else C);
               Updates : constant Boolean := Not_Null (Formal)
                 and then Tree_Ptr_Of (Formal).all in Param_Decl.Tree
                 and then
                   (Param_Decl.Param_Is_Var
                      (Param_Decl.Tree (Tree_Ptr_Of (Formal).all).Kind)
                    or else (Callee /= null
                             and then Is_Updated_Through (Callee, Formal)))
                 and then not (I = 1 and then Is_Reading_Element);
            begin
               Inner.Is_Element_Read := False;
               Inner.Is_Exempt := Is_Parallel_Call
                 and then (Updates or else Is_Composite
                             (Formal_Type (Callee, Formal)));
               Walk (Actual, Inner, Updates);
            end;
         end;
      end loop;
   end Walk_Call;

   function Is_Dispatching (Call_Sem : Call_Sem_Ptr; T : Invocation.Tree)
     return Boolean is
   --  Return True if the operand that controls the call is class-wide
      Callee : constant Operation_Sem_Ptr := Call_Sem.Op_Sem;
   begin
      if Call_Sem.Polymorphic_Param_Index /= 0 then
         return True;
      elsif Callee = null or else Is_Null (Callee.Definition)
        or else Op_Tree (Callee).all not in Operation.Tree
      then
         return False;
      end if;
      declare
         Inputs : constant Lists.List :=
           Operation.Tree (Op_Tree (Callee).all).Operation_Inputs;
      begin
         return
           (for some I in 1 .. Integer'Min
              (Lists.Length (Inputs), Lists.Length (T.Operands)) =>
                Resolved_Type (Lists.Nth_Element (T.Operands, I)) /= null
                and then Resolved_Type
                  (Lists.Nth_Element (T.Operands, I)).Is_Polymorphic
                and then Resolved_Type
                  (Lists.Nth_Element (Inputs, I)) /= null
                and then not Resolved_Type
                  (Lists.Nth_Element (Inputs, I)).Is_Polymorphic);
      end;
   end Is_Dispatching;

   function Allocated_Type (Allocator : Optional_Tree; From : Region_Ptr)
     return Sym_Ptr
   is
   --  Allocator is "new_object" (Mark'Default_Object), or has a qualified
   --  expression, which can't be of a task type
      Value : constant Optional_Tree := First_Operand (Allocator);
   begin
      return
        (if Is_Null (Value) or else Tree_Ptr_Of (Value).all not in
           Property.Tree
         then null
         else Strict_Ada.Type_Symbol
           (Property.Tree (Tree_Ptr_Of (Value).all).Operand, From));
   end Allocated_Type;

   function Is_Part (Op : Operation.Tree; Sym : Sym_Ptr) return Boolean is
   --  Return True for an operation that the translation has made of a part of
   --  the enclosing body, such as an accept statement, or for its own use
     (Op.Operation_Kind = Operation.Lambda_Operation
      or else Operation."/=" (Op.Loop_Part, Operation.Not_A_Loop_Body)
      or else
        (Sym /= null and then Is_Hidden (Sym)
         and then
           (not Is_Unit_Operation (Sym)
            or else Ada.Strings.Fixed.Index (Sym_Name (Sym), "@Op@") > 0)));

   function Is_Parallel (OT : Optional_Tree) return Boolean is
   --  Return True for a parallel loop or block.  A parallel loop with a
   --  procedural iterator has become a call with the body as an operand.
      use type Strings.U_String;
      T : Trees.Tree'Class renames Tree_Ptr_Of (OT).all;

      function Is_Parallel_Body (Operand : Optional_Tree) return Boolean is
        (Not_Null (Operand)
         and then
           (if Tree_Ptr_Of (Operand).all in Reference.Tree
            then Is_Parallel_Body
              (Reference.Tree (Tree_Ptr_Of (Operand).all).Referent)
            else Tree_Ptr_Of (Operand).all in Operation.Tree
              and then Operation.Tree
                (Tree_Ptr_Of (Operand).all).Loop_Is_Parallel));
   begin
      return
        (if T in For_Loop_Construct.Tree
         then For_Loop_Construct.Tree (T).Direction =
           For_Loop_Construct.Concurrent_Str
         elsif T in Binary.Tree
         then Binary."=" (Binary.Tree (T).Operator, Binary.Parallel_Stmt_Op)
         elsif T in Invocation.Tree
         then (for some I in 1 .. Lists.Length (Invocation.Tree (T).Operands) =>
                 Is_Parallel_Body
                   (Lists.Nth_Element (Invocation.Tree (T).Operands, I)))
         else False);
   end Is_Parallel;

   function Is_Bound (OT : Optional_Tree) return Boolean is
   --  Return True for an attribute that doesn't read the object, such as
   --  A'Length.  When A'Last (2) has been resolved, it is
   --  "@Last" ("indexing" (A, "@First" (A))).

      function Is_Bound_Name (Name : String) return Boolean is
        (Name in "@first" | "@last" | "@length" | "@range" | "@size"
           | "@class" | "@result" | "@alignment" | "@address" | "@tag"
             | "@constrained");

      function Is_Plain (Prefix : Optional_Tree) return Boolean is
      --  Return True if there is no call in the prefix of the attribute
        (Not_Null (Prefix)
         and then
           (Tree_Ptr_Of (Prefix).all in Identifier.Tree | Qualified_Name.Tree
            or else
              (Tree_Ptr_Of (Prefix).all in Selection.Tree
               and then Is_Plain
                 (Selection.Tree (Tree_Ptr_Of (Prefix).all).Prefix))
            or else
              (Is_Call (Prefix, "indexing")
               and then Is_Plain (First_Operand (Prefix))
               and then Is_Bound (Lists.Nth_Element
                 (Invocation.Tree (Tree_Ptr_Of (Prefix).all).Operands, 2)))));
   begin
      return Not_Null (OT)
        and then
          (if Tree_Ptr_Of (OT).all in Property.Tree
           then Is_Bound_Name (Lower (Image
             (Property.Tree (Tree_Ptr_Of (OT).all).Property_Id)))
           elsif Tree_Ptr_Of (OT).all in Invocation.Tree
             and then Is_Id (Invocation.Tree (Tree_Ptr_Of (OT).all).Prefix)
             and then Lists.Length
               (Invocation.Tree (Tree_Ptr_Of (OT).all).Operands) = 1
           then Is_Bound_Name (Lower (Image
                  (Invocation.Tree (Tree_Ptr_Of (OT).all).Prefix)))
             and then Is_Plain (First_Operand (OT))
           else False);
   end Is_Bound;

   procedure Walk (OT : Optional_Tree; C : Context; Updates : Boolean := False)
   is
      Tree : constant Optional_Tree := Resolved_Tree (OT);

      procedure Walk_Name is
      --  Check the reference to an object
         Element : Item := (Updates => Updates, others => <>);
         Found : Boolean;
      begin
         Find_Object (Tree, C, Element, Found);
         if Found then
            Check_Reference (Element, C, OT);
            Note_Reference (Element, C, OT);
         elsif Is_Checked (C)
           and then Op_Of (Resolved_Sym (Tree, C.From)) /= null
         then
            Note_Call (Op_Of (Resolved_Sym (Tree, C.From)), C);
            --  A call without parameters that has not been resolved
            Check_Effects
              (Set_For (Op_Of (Resolved_Sym (Tree, C.From))), C, OT, Tree);
            Check_Blocking (Op_Of (Resolved_Sym (Tree, C.From)), C, OT, Tree);
         elsif Tree_Ptr_Of (Tree).all in Selection.Tree then
            Walk (Selection.Tree (Tree_Ptr_Of (Tree).all).Prefix, C);
         end if;
      end Walk_Name;

      procedure Walk_Operands (T : Trees.Tree'Class) is
      begin
         for I in 1 .. Num_Operands (T) loop
            Walk (Nth_Operand (T, I), C);
         end loop;
      end Walk_Operands;

      procedure Walk_Invocation (T : Invocation.Tree) is
         Sem : constant Sem_Ptr :=
           (if T.Sem_Info = null then null
            else Underlying_Sem_Info (Sem_Ptr (T.Sem_Info)));
         D : constant Context := Not_Exempt (C);
      begin
         if Is_Array_Element (T) then
            Walk_Name;
         elsif Is_Call (Tree, "access_to") then
            --  An access value of an object that can be updated with it counts
            --  as an update
            if Op_Of (Resolved_Sym
              (Lists.Nth_Element (T.Operands, 1), C.From)) /= null
            then
               return;
            end if;
            Walk
              (Lists.Nth_Element (T.Operands, 1), D,
               Updates => Resolved_Type (Tree) = null
                 or else not Static.Is_Access_Type (Resolved_Type (Tree))
                 or else not Static.Is_Constant_Access (Resolved_Type (Tree)));
         elsif Is_Call (Tree, "deref") then
            declare
               Inner : Context := D;
            begin
               Inner.Is_Element_Read := not Updates;
               Walk (Lists.Nth_Element (T.Operands, 1), Inner);
            end;
         elsif Sem /= null and then Sem.all in Replaced_Call_Info'Class
           and then Not_Null (Replaced_Call_Ptr (Sem).Replacement)
         then
            Walk (Replaced_Call_Ptr (Sem).Replacement, C, Updates);
         elsif Sem /= null and then Sem.all in Call_Semantic_Info'Class then
            Walk_Call
              (Tree, T, Call_Sem_Ptr (Sem).Op_Sem,
               Is_Dispatching (Call_Sem_Ptr (Sem), T), D);
         elsif T.Kind = Invocation.Type_Conversion then
            Check_Conversion (Tree, C.From);
            for I in 1 .. Lists.Length (T.Operands) loop
               Walk (Lists.Nth_Element (T.Operands, I), C, Updates);
            end loop;
         elsif Sem = null and then Not_Null (T.Prefix)
           and then T.Kind in Invocation.Operation_Call
             | Invocation.General_Invocation
         then
            --  Not resolved
            Check_Conversion (Tree, C.From);
            Walk_Call
              (Tree, T, Op_Of (Resolved_Sym (T.Prefix, C.From)), False, D);
            if Is_Object (Resolved_Sym (T.Prefix, C.From)) then
               Walk (T.Prefix, D, Updates);
            end if;
         else
            Walk_List (T.Operands, D);
         end if;
      end Walk_Invocation;

      procedure Walk_Operator (T : Trees.Tree'Class) is
      --  The operator might be that of the user
         Sem : constant Sem_Ptr :=
           (if T.Sem_Info = null then null
            else Underlying_Sem_Info (Sem_Ptr (T.Sem_Info)));
      begin
         if Is_Checked (C) and then Sem /= null
           and then Sem.all in Resolved_Operation_Info'Class
           and then Resolved_Op_Ptr (Sem).Op_Sem /= null
         then
            Note_Call (Resolved_Op_Ptr (Sem).Op_Sem, C);
            Check_Effects
              (Set_For (Resolved_Op_Ptr (Sem).Op_Sem), C, OT, OT);
            Check_Blocking (Resolved_Op_Ptr (Sem).Op_Sem, C, OT, OT);
         end if;
         Walk_Operands (T);
      end Walk_Operator;

      procedure Walk_Parallel is
      --  Tree is a parallel loop or block, or the body of a loop with a
      --  procedural iterator
         T : Trees.Tree'Class renames Tree_Ptr_Of (Tree).all;
         Construct : aliased Construct_Info;
         Around, Inner : Context := C;

         procedure Walk_Branches (OT : Optional_Tree) is
            T : Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
         begin
            if T in Binary.Tree
              and then Binary."="
                (Binary.Tree (T).Operator, Binary.Parallel_Stmt_Op)
            then
               Walk_Branches (Binary.Tree (T).Left_Operand);
               Construct.Thread := Construct.Thread + 1;
               Walk (Binary.Tree (T).Right_Operand, Inner);
            else
               Walk (OT, Inner);
            end if;
         end Walk_Branches;
      begin
         Around.Is_Nonblocking := True;
         Around.Is_Parallel := True;
         Inner := Around;
         Construct.Policy := Policy_Of (Tree);
         Construct.Outer := C.Construct;
         Inner.Construct := Construct'Unchecked_Access;
         if T in For_Loop_Construct.Tree then
            Construct.Kind := Parallel_Loop;
            Construct.Iterators := For_Loop_Construct.Tree (T).Iterators;
            --  They are evaluated once, by the thread around the loop, as is
            --  the prologue
            Walk_List (For_Loop_Construct.Tree (T).Prologue, C);
            Walk_List (Construct.Iterators, Around);
            declare
               Params : constant Lists.List :=
                 Strict_Ada.Chunk_Parameters (For_Loop_Construct.Tree (T));
            begin
               if not Lists.Is_Empty (Params) then
                  Construct.Iterators := Params;
               end if;
            end;
            Walk (For_Loop_Construct.Tree (T).Filter, Inner);
            Walk (For_Loop_Construct.Tree (T).Loop_Body, Inner);
         elsif T in Operation.Tree then
            Construct.Kind := Parallel_Loop;
            Walk (Operation.Tree (T).Statements, Inner);
         else
            Walk_Branches (Tree);
         end if;
         Check_Conflicts (Construct);
      end Walk_Parallel;
   begin
      if Is_Null (Tree) or else Is_Bound (OT) then
         return;
      elsif Tree_Ptr_Of (Tree).all in Operation.Tree
        and then Operation.Tree (Tree_Ptr_Of (Tree).all).Loop_Is_Parallel
      then
         Walk_Parallel;
         return;
      elsif Is_Parallel (Tree) then
         if Tree_Ptr_Of (Tree).all not in Invocation.Tree then
            Walk_Parallel;
            return;
         elsif not C.Is_Parallel then
            declare
               Inner : Context := C;
            begin
               Inner.Is_Nonblocking := True;
               Inner.Is_Parallel := True;
               Walk (OT, Inner, Updates);
               return;
            end;
         end if;
      elsif C.Is_Exempt
        and then Tree_Ptr_Of (Tree).all not in Invocation.Tree
          | Identifier.Tree | Selection.Tree | Qualified_Name.Tree
      then
         Walk (OT, Not_Exempt (C), Updates);
         return;
      end if;
      if C.Is_Nonblocking and then Is_Call (OT, "new_object") then
         Check_No_Task (Allocated_Type (OT, C.From), C, OT);
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (Tree).all;
      begin
         if T in Identifier.Tree | Qualified_Name.Tree | Selection.Tree then
            Walk_Name;
         elsif T in Invocation.Tree then
            Walk_Invocation (Invocation.Tree (T));
         elsif T in Assign_Stmt.Tree then
            Walk (Assign_Stmt.Tree (T).LHS, C, Updates => True);
            Check_Access_Value
              (Assign_Stmt.Tree (T).RHS,
               Strict_Ada.Subtype_Of (Assign_Stmt.Tree (T).LHS, C.From),
               C.From);
            Walk
              (Assign_Stmt.Tree (T).RHS, C,
               Updates => Assign_Stmt.Tree (T).Assign_Operator in
                 Assign_Stmt.Swap_Op | Assign_Stmt.Move_Op
                   | Assign_Stmt.Combine_Move_Op);
         elsif T in Obj_Decl.Tree then
            if not Obj_Decl.Tree (T).Is_Ref then
               if C.Is_Nonblocking then
                  Check_No_Task
                    (Strict_Ada.Type_Symbol (Obj_Decl.Tree (T).Obj_Type, C.From),
                     C, Tree);
               end if;
               Check_Access_Value
                 (Obj_Decl.Tree (T).Obj_Value,
                  Strict_Ada.Type_Symbol (Obj_Decl.Tree (T).Obj_Type, C.From),
                  C.From);
               Walk (Obj_Decl.Tree (T).Obj_Value, C);
            end if;
         elsif T in Operation.Tree and then Not_Null (OT)
           and then Tree_Ptr_Of (OT).all
             in Identifier.Tree | Qualified_Name.Tree | Selection.Tree
         then
            --  The name of a function, resolved to its declaration: a call
            --  without parameters
            if Is_Checked (C)
              and then Op_Of (Resolved_Sym (OT, C.From)) /= null
            then
               Note_Call (Op_Of (Resolved_Sym (OT, C.From)), C);
               Check_Effects
                 (Set_For (Op_Of (Resolved_Sym (OT, C.From))), C, OT, OT);
               Check_Blocking (Op_Of (Resolved_Sym (OT, C.From)), C, OT, OT);
            end if;
         elsif T in Operation.Tree then
            if Is_Part (Operation.Tree (T), Resolved_Sym (Tree, C.From)) then
               Walk (Operation.Tree (T).Statements, C);
            end if;
         elsif T in Reference.Tree then
            Walk (Reference.Tree (T).Referent, C);
         elsif T in Block_Stmt.Tree then
            declare
               Inner : Context := C;
            begin
               if T.Sem_Info /= null
                 and then T.Sem_Info.all in Composite_Stmt_Semantic_Info'Class
                 and then Composite_Stmt_Sem_Ptr (T.Sem_Info).Nested_Region /= null
               then
                  --  Names of a local package or of a block statement
                  Inner.From := Composite_Stmt_Sem_Ptr (T.Sem_Info).Nested_Region;
               end if;
               Walk (Block_Stmt.Tree (T).Block_Body, Inner);
            end;
         elsif T in Property.Tree then
            if not Is_Bound (Tree) then
               Walk (Property.Tree (T).Operand, C);
            end if;
         elsif T in Type_Decl.Tree | Param_Decl.Tree then
            null;
         elsif T in Module.Tree then
            --  A local package
            if not Module.Tree (T).Treat_As_Type
              and then Is_Null (Module.Tree (T).Renamed)
            then
               Walk_List (Module.Tree (T).Module_Exports, C);
               Walk_List (Module.Tree (T).Module_Implements, C);
               Walk_List (Module.Tree (T).Class_Locals, C);
            end if;
         elsif T in Unary.Tree | Binary.Tree then
            Walk_Operator (T);
         else
            Walk_Operands (T);
         end if;
      end;
   end Walk;

   procedure Check_Assertions (Op_Sem : Operation_Sem_Ptr; Set : Global_Set)
   is
   --  Check the references in the pre- and postconditions of a subprogram
      Op : Operation.Tree renames Operation.Tree (Op_Tree (Op_Sem).all);
      C : constant Context :=
        (Op_Sem => Op_Sem, Set => Set, From => Region_Of (Op_Sem),
         Is_Nonblocking => not Allows_Blocking (Op_Sem, Explicit_Only => True),
         Is_Parallel => False,
         Construct => null,
         Is_Exempt => False, Is_Element_Read => False,
         Where => Null_Optional_Tree);
      Is_Checked_Assertion : constant Boolean :=
        not Allows_Everything (Set) or else C.Is_Nonblocking;
   begin
      if Is_Checked_Assertion then
         Walk (Op.Preconditions, C);
         Walk (Op.Postconditions, C);
      end if;
   end Check_Assertions;

   function Is_Dispatching_Operation (Op_Sem : Operation_Sem_Ptr)
     return Boolean is
   --  Return True for a primitive operation of a tagged type
      Op : Operation.Tree renames Operation.Tree (Op_Tree (Op_Sem).all);
      Region : constant Region_Ptr :=
        (if Op_Sem.Associated_Symbol = null then null
         else Op_Sem.Associated_Symbol.Enclosing_Region);

      function Is_Controlling (Param : Optional_Tree) return Boolean is
         Mark : constant Optional_Tree :=
           (if Tree_Ptr_Of (Param).all in Param_Decl.Tree
            then Qualifier.Unqualified_Tree
              (Param_Decl.Tree (Tree_Ptr_Of (Param).all).Param_Type)
            else Null_Optional_Tree);
         Sym : Sym_Ptr;
      begin
         if Is_Null (Mark) or else Strict_Ada.Is_Class_Wide (Mark)
           or else (Resolved_Type (Param) /= null
                    and then Resolved_Type (Param).Is_Polymorphic)
         then
            return False;
         end if;
         Sym := Strict_Ada.Type_Symbol (Mark, Region);
         if Sym /= null and then Strict_Ada.Designated_Type (Sym) /= null
           and then Tree_Ptr_Of (Mark).all in Qualified_Name.Tree
         then
            --  An access parameter
            Sym := Strict_Ada.Designated_Type (Sym);
         end if;
         return Sym /= null
           and then
             (Sym.Enclosing_Region = Region
              or else Sym.Enclosing_Region = Region.Enclosing_Region)
           --  The operation might be a copy in the region of the type
           and then Strict_Ada.Is_Tagged (Sym);
      end Is_Controlling;
   begin
      return Region /= null
        and then (Region.Kind = Module_Region_Kind
                  or else Is_Local_Package_Region (Region))
        and then
          ((for some I in 1 .. Lists.Length (Op.Operation_Inputs) =>
              Is_Controlling (Lists.Nth_Element (Op.Operation_Inputs, I)))
           or else
             (for some I in 1 .. Lists.Length (Op.Operation_Outputs) =>
                Is_Controlling (Lists.Nth_Element (Op.Operation_Outputs, I))));
   end Is_Dispatching_Operation;

   ------------------ Operations for other packages ------------------

   Check_Library : constant Boolean :=
     Ada.Environment_Variables.Exists ("A2XI_CHECK_LIBRARY");

   function Is_In_Library
     (Pos : Source_Positions.Source_Position) return Boolean is
     (not Check_Library
      and then Ada.Strings.Fixed.Index
        (Strings.To_String (Strings.To_U_String (Pos.File)),
         "/ada_rts/") > 0);

   function Is_In_Library (Op_Sem : Operation_Sem_Ptr) return Boolean is
     (Is_In_Library (Find_Source_Pos (Op_Sem.Definition)));

   procedure Check_Overriding_Modes (Op_Sem : Operation_Sem_Ptr) is
   --  Check that each name with an overriding mode is a parameter of Op_Sem
   --  or a formal object
      Value : constant Optional_Tree :=
        Aspect_Value (Aspects_Of (Op_Sem), "global");
      Inputs : constant Lists.List :=
        Operation.Tree (Op_Tree (Op_Sem).all).Operation_Inputs;
      Elements : Lists.List;

      function Is_Param (Name : Optional_Tree) return Boolean is
        (for some I in 1 .. Lists.Length (Inputs) =>
           Tree_Ptr_Of (Lists.Nth_Element (Inputs, I)).all in Param_Decl.Tree
             and then Lower (Image (Param_Decl.Tree (Tree_Ptr_Of
               (Lists.Nth_Element (Inputs, I)).all).Name)) =
                 Lower (Image (Name)));
   begin
      if Is_Null (Value) or else Is_Unspecified (Value)
        or else Image (Value) = "null"
      then
         return;
      end if;
      Elements := Invocation.Tree (Tree_Ptr_Of (Value).all).Operands;
      for I in 1 .. Lists.Length (Elements) loop
         declare
            Element : Reference.Tree renames Reference.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Elements, I)).all);
            Names : constant Lists.List := Invocation.Tree
              (Tree_Ptr_Of (Element.Referent).all).Operands;
         begin
            if Is_Overriding (Image (Element.Key)) then
               for J in 1 .. Lists.Length (Names) loop
                  if not Is_Param (Lists.Nth_Element (Names, J)) then
                     Report
                       (Lists.Nth_Element (Names, J),
                        "Only a formal parameter can have an overriding mode");
                  end if;
               end loop;
            end if;
         end;
      end loop;
   end Check_Overriding_Modes;

   procedure Check_Nonblocking_Value
     (Aspects : Lists.List; From : Region_Ptr)
   is
   --  Check that the value of the aspect, if it is given, is static
      Value : constant Optional_Tree := Aspect_Value (Aspects, "nonblocking");
      Known : Boolean := True;
      Ignored : Boolean := False;
   begin
      if Not_Null (Value)
        and then
          (From.Kind /= Module_Region_Kind
           or else Num_Symbols_In_Region (From) > 0)
         --  The region of a generic unit is empty.  Its instances are
         --  checked, and at least one is made for the purpose.
      then
         Ignored := Loop_Rules.Static_Boolean (Value, From, Known);
      end if;
      if not Known then
         Report
           (Value, "The value of Nonblocking must be a static expression of "
            & "type Boolean");
      end if;
   end Check_Nonblocking_Value;

   procedure Check_Composite (Sym : Sym_Ptr; Value : Optional_Tree) is
   --  Check the rules for a nonblocking type or subtype Sym.  Value is that
   --  of its aspect.
      Its_Type : constant Sym_Ptr := Strict_Ada.Declared_Type (Sym);
      Region   : constant Region_Ptr := Sym.Enclosing_Region;

      function Is_In_Sample (Of_Type : Sym_Ptr) return Boolean is
      --  Return True if the type might be a formal type of a generic unit
      --  that is being checked.  The actual type decides.
        (Of_Type.Enclosing_Region /= null
         and then Of_Type.Enclosing_Region.Associated_Symbol /= null
         and then Ada.Strings.Fixed.Index
           (Sym_Name (Of_Type.Enclosing_Region.Associated_Symbol),
            "@Sample") > 0);

      function Type_Name (Of_Type : Sym_Ptr) return String is
      --  Array types have aliases with hidden names for their components
        (if Is_Hidden (Of_Type) and then Strict_Ada.Parent (Of_Type) /= null
         then Type_Name (Strict_Ada.Parent (Of_Type))
         else Sym_Name (Of_Type));

      procedure Check_Component (Comp_Type : Sym_Ptr; Where : Optional_Tree)
      is
      begin
         if Comp_Type /= null and then Subtype_Allows_Blocking (Comp_Type)
           and then not Is_In_Sample (Strict_Ada.Declared_Type (Comp_Type))
         then
            Report
              (Where, "The type of a component of " & Sym_Name (Sym)
               & " must be nonblocking, since " & Sym_Name (Sym)
               & " is; " & Type_Name (Comp_Type) & " is not");
         end if;
      end Check_Component;

      procedure Check_Controlling (Op_Sym : Sym_Ptr) is
      --  Check Initialize, Adjust or Finalize of the type
         Is_Inherited : Boolean := False;

         procedure Note (Old : Sym_Ptr) is
         begin
            if Op_Of (Old) /= null and then Is_In_Library (Op_Of (Old)) then
               Is_Inherited := True;
            end if;
         end Note;
         Inputs : Lists.List;
      begin
         if Op_Of (Op_Sym) = null or else Is_Null (Op_Sym.Definition)
           or else Tree_Ptr_Of (Op_Sym.Definition).all not in Operation.Tree
         then
            return;
         end if;
         Inputs := Operation.Tree
           (Tree_Ptr_Of (Op_Sym.Definition).all).Operation_Inputs;
         if Lists.Length (Inputs) /= 1
           or else Formal_Type (Op_Of (Op_Sym), Lists.Nth_Element (Inputs, 1))
             /= Its_Type
         then
            return;
         end if;
         Strict_Ada.Visit_Overridden (Op_Sym, Note'Access);
         if Is_Inherited and then Allows_Blocking (Op_Of (Op_Sym)) then
            Report
              (Value, Sym_Name (Op_Sym) & " of type " & Sym_Name (Sym)
               & " must be nonblocking, since the type is");
         end if;
      end Check_Controlling;

      Unit : Sym_Ptr;
   begin
      if Its_Type = null or else Its_Type /= Sym then
         return;
      elsif Strict_Ada.Is_Array (Its_Type) then
         Check_Component
           (Strict_Ada.Find (Strict_Ada.Row_Type (Its_Type, 20), "Comp"),
            Value);
      elsif Strict_Ada.Is_Record (Its_Type) then
         Unit := Lookup_In_Region (Region, Its_Type.Str);
         while Unit /= null loop
            if Unit.Kind = Module_Sym_Kind and then Unit.Nested_Region /= null
            then
               for I in 1 .. Num_Symbols_In_Region (Unit.Nested_Region) loop
                  declare
                     Comp : constant Sym_Ptr :=
                       Nth_Symbol_In_Region (Unit.Nested_Region, I);
                  begin
                     if Is_Object (Comp) and then not Is_Hidden (Comp)
                       and then Tree_Ptr_Of (Comp.Definition).all
                         in Obj_Decl.Tree
                     then
                        Check_Component
                          (Strict_Ada.Symbol_Type (Comp), Obj_Decl.Tree
                             (Tree_Ptr_Of (Comp.Definition).all).Obj_Type);
                        Walk
                          (Obj_Decl.Tree (Tree_Ptr_Of
                             (Comp.Definition).all).Obj_Value,
                           (Op_Sem => null, From => Unit.Nested_Region,
                            Is_Nonblocking => True, others => <>));
                     end if;
                  end;
               end loop;
            end if;
            Unit := Next_Homonym_In_Region (Unit);
         end loop;
         for I in 1 .. Num_Symbols_In_Region (Region) loop
            if Lower (Sym_Name (Nth_Symbol_In_Region (Region, I))) in
              "initialize" | "adjust" | "finalize"
            then
               Check_Controlling (Nth_Symbol_In_Region (Region, I));
            end if;
         end loop;
      end if;
   end Check_Composite;

   procedure Check_Marker (Op_Sem : Operation_Sem_Ptr) is
   --  Op_Sem is T@Blocking.  Check the rules for the aspect of T.
      Name  : constant String := Sym_Name (Op_Sem.Associated_Symbol);
      Sym   : constant Sym_Ptr := Lookup_In_Region
        (Op_Sem.Associated_Symbol.Enclosing_Region, Strings.String_Lookup
           (Name (Name'First .. Name'Last - Marker'Length)));
      Value : constant Optional_Tree :=
        Aspect_Value (Aspects_Of (Op_Sem), "nonblocking");
      Old   : Sym_Ptr;
      Known : Boolean;
   begin
      if Loop_Rules.Static_Boolean (Value, Region_Of (Op_Sem), Known)
        and then Known and then Sym /= null
      then
         Check_Composite (Sym, Value);
         return;
      elsif not Known or else Sym = null then
         return;
      end if;
      Old := Strict_Ada.Parent (Sym);
      if Old /= null and then not Subtype_Allows_Blocking (Old) then
         Report
           (Value, Sym_Name (Sym) & " can't allow blocking, since "
            & Sym_Name (Old) & " is nonblocking");
      end if;
   end Check_Marker;

   Parallel_Marker : constant String := "@Parallel";
   --  T@Parallel is made by the parser if type T has the aspect
   --  Parallel_Calls

   function Has_Parallel_Calls (Op_Sem : Operation_Sem_Ptr) return Boolean is
      Next : Operation_Sem_Ptr := Op_Sem;
      Result : Boolean := False;

      procedure Check_Overridden (Old : Sym_Ptr) is
      begin
         if Op_Of (Old) /= null and then Has_Parallel_Calls (Op_Of (Old)) then
            Result := True;
         end if;
      end Check_Overridden;
   begin
      for I in 1 .. 20 loop
         exit when Next = null;
         Next := Declaration (Next);
         if Next_Equivalent (Next) = null then
            Next := Represented (Next);
         end if;
         declare
            Value : constant Optional_Tree :=
              Aspect_Value (Aspects_Of (Next), "parallel_calls");
         begin
            if Not_Null (Value) then
               return Aspect_Is_True (Value, Region_Of (Next));
            elsif Next_Equivalent (Next) = null then
               if Next.Associated_Symbol /= null
                 and then Is_In_Strict_Ada (Next)
                 and then Tree_Ptr_Of (Next.Associated_Symbol.Definition).all
                   in Operation.Tree
                 --  Not a parameter of an access-to-subprogram type
                 and then not Is_Hidden (Next.Associated_Symbol)
               then
                  Strict_Ada.Visit_Overridden
                    (Next.Associated_Symbol, Check_Overridden'Access);
               end if;
               return Result;
            end if;
         end;
         Next := Next_Equivalent (Next);
      end loop;
      return False;
   end Has_Parallel_Calls;

   procedure Check_Parallel_Type (Op_Sem : Operation_Sem_Ptr) is
   --  Op_Sem is T@Parallel.  If the aspect of T is True, then check that T is
   --  synchronized, or that its primitive subprograms have the aspect.
      Region : constant Region_Ptr :=
        Op_Sem.Associated_Symbol.Enclosing_Region;
      Name   : constant String := Sym_Name (Op_Sem.Associated_Symbol);
      Sym    : constant Sym_Ptr := Lookup_In_Region
        (Region, Strings.String_Lookup
           (Name (Name'First .. Name'Last - Parallel_Marker'Length)));
      Value  : constant Optional_Tree :=
        Aspect_Value (Aspects_Of (Op_Sem), "parallel_calls");
      Known  : Boolean;

      function Is_Completion (Op_Sym : Sym_Ptr) return Boolean is
      --  Return True if Op_Sym is a body that completes a declaration.  The
      --  bodies have not been analyzed yet, so there is no Spec_Sem.
         Other : Sym_Ptr;
      begin
         if not Op_Of (Op_Sym).Is_Def then
            return False;
         end if;
         Other := Lookup_In_Region (Region, Op_Sym.Str);
         while Other /= null loop
            if Op_Of (Other) /= null and then not Op_Of (Other).Is_Def
              and then Strict_Ada.Is_For (Other, Sym)
            then
               return True;
            end if;
            Other := Next_Homonym_In_Region (Other);
         end loop;
         return False;
      end Is_Completion;
   begin
      if not Loop_Rules.Static_Boolean (Value, Region_Of (Op_Sem), Known)
        or else not Known or else Sym = null
        or else Is_Unit_Type (Strict_Ada.Declared_Type (Sym))
        or else not Strict_Ada.Is_Record (Strict_Ada.Declared_Type (Sym))
      then
         return;
      end if;
      for I in 1 .. Num_Symbols_In_Region (Region) loop
         declare
            Op_Sym : constant Sym_Ptr := Nth_Symbol_In_Region (Region, I);
         begin
            if Op_Of (Op_Sym) /= null and then not Is_Hidden (Op_Sym)
              and then Lower (Sym_Name (Op_Sym)) not in
                "initialize" | "finalize"
              and then Strict_Ada.Is_For (Op_Sym, Sym)
              and then not Is_Completion (Op_Sym)
              and then not Has_Parallel_Calls (Op_Of (Op_Sym))
            then
               Report
                 (Op_Sym.Definition, Sym_Name (Op_Sym)
                  & " must have the aspect Parallel_Calls, since type "
                  & Sym_Name (Sym) & " has it");
            end if;
         end;
      end loop;
   end Check_Parallel_Type;

   function Implementation_Error
     (Unit_Op, Old : Sym_Ptr; Name, Whose : String) return String is
   begin
      if Op_Of (Unit_Op) = null or else Op_Of (Old) = null then
         return "";
      elsif Allows_Blocking (Op_Of (Unit_Op))
        and then not Allows_Blocking (Op_Of (Old))
      then
         return
           (if Is_Entry (Op_Of (Unit_Op)) then "entry " & Name & " cannot implement "
              & "the procedure of interface " & Whose & ", which is "
              & "nonblocking"
            else Name & " must be nonblocking, since it implements a "
              & "nonblocking subprogram of interface " & Whose);
      end if;
      declare
         Missing : constant Item_Vectors.Vector := Difference
           (Set_For (Op_Of (Unit_Op)), Set_For (Op_Of (Old), Class_Wide => True));
      begin
         return
           (if Missing.Is_Empty then ""
            else "The Global'Class aspect of " & Name & " of interface "
              & Whose & " does not allow this operation to "
              & (if Missing (1).Updates then "update " else "read ")
              & Image (Missing (1)));
      end;
   end Implementation_Error;

   procedure Check_Aspects
     (Op_Sem : Operation_Sem_Ptr; From : Region_Ptr)
   is
      Op : Operation.Tree renames Operation.Tree (Op_Tree (Op_Sem).all);
      Region : constant Region_Ptr :=
        (if Region_Of (Op_Sem) = null then From else Region_Of (Op_Sem));
      Mine : constant Optional_Tree := Aspect_Value (Op.Aspects, "global");
      Class_Wide : constant Optional_Tree :=
        Aspect_Value (Op.Aspects, "global'class");
      Set : Global_Set;

      procedure Check_Ancestor (Class_Set : Global_Set; Whose : String) is
      --  Check that the aspect is within Global'Class of an ancestor
         Missing : constant Item_Vectors.Vector :=
           Difference (Set, Class_Set);
      begin
         if not Missing.Is_Empty then
            Report
              (Missing (1).Name, "The Global'Class aspect of " & Whose
               & " does not allow " & Sym_Name (Op_Sem.Associated_Symbol)
               & (if Missing (1).Updates then " to update " else " to read ")
               & Image (Missing (1)));
         end if;
      end Check_Ancestor;

      procedure Check_Overridden (Old : Sym_Ptr) is
      begin
         if Op_Of (Old) /= null then
            Check_Ancestor
              (Set_For (Op_Of (Old), Class_Wide => True),
               "the overridden subprogram");
         end if;
      end Check_Overridden;

      Value : constant Optional_Tree :=
        Aspect_Value (Op.Aspects, "nonblocking");

      procedure Check_Nonblocking (Old : Sym_Ptr) is
      --  Op_Sem, which has the aspect with the value False, overrides Old
      begin
         if Op_Of (Old) /= null and then not Allows_Blocking (Op_Of (Old)) then
            Report
              (Value, Sym_Name (Op_Sem.Associated_Symbol) & " must be "
               & "nonblocking, since it overrides a nonblocking subprogram");
         end if;
      end Check_Nonblocking;
   begin
      if Is_In_Library (Op_Sem) then
         return;
      end if;
      if Not_Null (Value) and then Op_Sem.Associated_Symbol /= null
        and then Allows_Blocking (Op_Sem)
      then
         Strict_Ada.Visit_Overridden
           (Op_Sem.Associated_Symbol, Check_Nonblocking'Access);
      end if;
      if Not_Null (Mine) then
         Check_Overriding_Modes (Op_Sem);
         Set := Set_Of (Mine, Region, Diagnose => True);
      end if;
      Check_Nonblocking_Value (Op.Aspects, Region);
      if Op_Sem.Associated_Symbol /= null
        and then Ada.Strings.Fixed.Index
          (Sym_Name (Op_Sem.Associated_Symbol), Marker) > 0
      then
         Check_Marker (Op_Sem);
      end if;
      if Op_Sem.Associated_Symbol /= null
        and then Ada.Strings.Fixed.Index
          (Sym_Name (Op_Sem.Associated_Symbol), Parallel_Marker) > 0
      then
         Check_Parallel_Type (Op_Sem);
      end if;
      Check_Assertions (Op_Sem, Set);
      if Not_Null (Class_Wide) then
         if not Is_Dispatching_Operation (Op_Sem) then
            Report
              (Class_Wide, "Global'Class is only allowed for a dispatching "
               & "subprogram");
         else
            Check_Ancestor
              (Set_Of (Class_Wide, Region, Diagnose => True),
               "this subprogram");
         end if;
      end if;
      if Set.Is_Known and then Op_Sem.Associated_Symbol /= null then
         Strict_Ada.Visit_Overridden
           (Op_Sem.Associated_Symbol, Check_Overridden'Access);
      end if;
   end Check_Aspects;

   procedure Check_Aspects
     (Aspects : Lists.List; From : Region_Ptr;
      Inside : Region_Ptr := null)
   is
      Value : constant Optional_Tree := Aspect_Value (Aspects, "global");
      Ignored : Global_Set;
   begin
      if Not_Null (Value) and then not Is_In_Library (Find_Source_Pos (Value))
      then
         Ignored := Set_Of (Value, From, Diagnose => True);
      end if;
      if not Is_In_Library
        (Find_Source_Pos (Aspect_Value (Aspects, "nonblocking")))
      then
         Check_Nonblocking_Value
           (Aspects, (if Inside /= null then Inside else From));
      end if;
   end Check_Aspects;

   procedure Add_Defaults (Aspects : in out Lists.List; From : Region_Ptr) is
      Region : Region_Ptr := From;

      procedure Add (Mark : String; Given : Lists.List) is
         Value : constant Optional_Tree := Aspect_Value (Given, Mark);
      begin
         if Not_Null (Value) and then Is_Null (Aspect_Value (Aspects, Mark))
           --  Other names might have no meaning at the place of the instance
           and then (Mark /= "global"
                     or else Is_In_Library (Find_Source_Pos (Value)))
         then
            Lists.Append
              (Aspects, Reference.Make
                 (Key => Identifier.Make (Mark, Find_Source_Pos (Value)),
                  Referent => Copy_Tree (Value)));
         end if;
      end Add;
   begin
      while Region /= null and then Region.Kind = Module_Region_Kind loop
         declare
            Sym : constant Sym_Ptr := Region.Associated_Symbol;
         begin
            if Sym /= null and then Not_Null (Sym.Definition)
              and then Tree_Ptr_Of (Sym.Definition).all in Module.Tree
            then
               Add ("nonblocking", Module.Tree
                      (Tree_Ptr_Of (Sym.Definition).all).Aspects);
               Add ("global", Module.Tree
                      (Tree_Ptr_Of (Sym.Definition).all).Aspects);
               Add ("pure", Module.Tree
                      (Tree_Ptr_Of (Sym.Definition).all).Aspects);
            end if;
            exit when Is_Child_Unit (Sym);
         end;
         Region := Region.Enclosing_Region;
      end loop;
   end Add_Defaults;

   procedure Check_Actual (Op_Sem : Operation_Sem_Ptr) is
      Op : Operation.Tree renames Operation.Tree (Op_Tree (Op_Sem).all);
      Value : constant Optional_Tree :=
        Aspect_Value (Op.Aspects, "nonblocking");
   begin
      if Op.Is_Formal and then Not_Null (Value)
        and then Aspect_Is_True (Value, Region_Of (Op_Sem))
        and then Op_Sem.Equiv_To /= null
        and then Allows_Blocking (Op_Sem.Equiv_To)
        and then not Is_Unknown_Formal (Op_Sem.Equiv_To)
      then
         Report
           (Op.Op_Equiv, "The actual subprogram for "
            & Sym_Name (Op_Sem.Associated_Symbol) & " must be nonblocking, "
            & "since the formal subprogram is");
      end if;
   end Check_Actual;

   procedure Check_Type (T : Type_Decl.Tree; From : Region_Ptr) is
      Actual : Sym_Ptr;
   begin
      if Is_Null (T.Post_Annotation) or else Is_Null (T.Type_Definition)
        or else Is_Null (Aspect_Value
          (Annotation.Tree (Tree_Ptr_Of (T.Post_Annotation).all).Annotations,
           "nonblocking"))
        or else not Aspect_Is_True
          (Aspect_Value (Annotation.Tree
             (Tree_Ptr_Of (T.Post_Annotation).all).Annotations,
              "nonblocking"), From)
        or else Lookup_In_Region
          (From, Strings.String_Lookup (Subtree_Image (T.Name) & Marker))
             /= null
        --  Not in an instance
      then
         return;
      end if;
      Actual := Strict_Ada.Type_Symbol (T.Type_Definition, From);
      if Actual /= null and then Subtype_Allows_Blocking (Actual) then
         Report
           (T.Type_Definition, "The actual type " & Sym_Name (Actual) & " for "
            & Subtree_Image (T.Name)
            & " must be nonblocking, since the formal type is");
      end if;
   end Check_Type;

   procedure Check_Body (Op_Sem : Operation_Sem_Ptr) is
      Op : Operation.Tree renames Operation.Tree (Op_Tree (Op_Sem).all);
      Construct : aliased Construct_Info;
   begin
      if Is_Null (Op.Statements) or else Op_Sem.Associated_Symbol = null
        or else Op.Is_Implementation
        --  See Implementation_Error
        or else Op.Is_Inherited
        or else Is_In_Library (Op_Sem)
        or else
          (Is_Part (Op, Op_Sem.Associated_Symbol)
           --  The function for a predicate can have it
           and then Is_Null (Aspect_Value (Op.Aspects, "nonblocking")))
        --  Made for the value of a constant, or of a component
        or else Sym_Name (Op_Sem.Associated_Symbol) (1) = '$'
      then
         return;
      end if;
      if Is_Unit_Operation (Op_Sem.Associated_Symbol) then
         Construct.Kind := Task_Body;
         Construct.Policy := Policy_Of (Op.Name);
      end if;
      Walk
        (Op.Statements,
         (Op_Sem => Op_Sem,
          Is_Nonblocking => not Allows_Blocking
            (Op_Sem, Explicit_Only => True),
          Is_Parallel => False,
          Construct =>
            (if Construct.Policy.Checks = No_Conflicts then null
             else Construct'Unchecked_Access),
          Is_Exempt => False, Is_Element_Read => False,
          Set    => Set_For (Op_Sem, Explicit_Only => True),
          From   => (if Op_Sem.Body_Region /= null then Op_Sem.Body_Region
                     else Region_Of (Op_Sem)),
          Where  => Null_Optional_Tree));
      if Construct.Policy.Checks /= No_Conflicts then
         Check_Task (Construct, Op_Sem);
      end if;
   end Check_Body;

   procedure Check_Object (Obj : Obj_Decl.Tree; From : Region_Ptr) is
      C : constant Context :=
        (Op_Sem => null, From => From,
         Is_Nonblocking => not Region_Allows_Blocking
           (From, Explicit_Only => True),
         others => <>);
   begin
      if not Obj.Is_Ref and then not Is_In_Library (Obj.Source_Pos) then
         if C.Is_Nonblocking then
            Check_No_Task
              (Strict_Ada.Type_Symbol (Obj.Obj_Type, From), C, Obj.Obj_Type);
         end if;
         Check_Access_Value
           (Obj.Obj_Value, Strict_Ada.Type_Symbol (Obj.Obj_Type, From), From);
         Walk (Obj.Obj_Value, C);
      end if;
   end Check_Object;

end PSC.Trees.Semantics.Globals;
