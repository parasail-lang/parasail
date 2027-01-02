------------------------------------------------------------------------------
--                              P A R A S A I L                             --
--                                                                          --
--                     Copyright (C) 2012-2021, AdaCore                     --
--                                                                          --
-- This is free software;  you can redistribute it  and/or modify it  under --
-- terms of the  GNU General Public License as published  by the Free Soft- --
-- ware  Foundation;  either version 3,  or (at your option) any later ver- --
-- sion.  This software is distributed in the hope  that it will be useful, --
-- but WITHOUT ANY WARRANTY;  without even the implied warranty of MERCHAN- --
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE.                            --
--                                                                          --
-- As a special exception under Section 7 of GPL version 3, you are granted --
-- additional permissions described in the GCC Runtime Library Exception,   --
-- version 3.1, as published by the Free Software Foundation. See           --
-- documentation/COPYING3 and documentation/GCC_RUNTIME3_1 for details.     --
--                                                                          --
-- In particular,  you can freely  distribute your programs  built with     --
-- the ParaSail, Sparkel, Javallel, or Parython compiler, including any     --
-- required library run-time units written in Ada or in any of the above    --
-- languages, using any licensing terms  of your choosing.                  --
--                                                                          --
-- The ParaSail language and implementation were originally developed by    --
-- S. Tucker Taft.                                                          --
------------------------------------------------------------------------------

with Ada.Containers.Hashed_Maps;
with Ada.Unchecked_Conversion;
with System.Storage_Elements;

with PSC.Interpreter.Builtins;
with PSC.Interpreter.Finalization;
with PSC.Interpreter.Tasking;
with PSC.Strings;
pragma Elaborate (PSC.Interpreter.Builtins);
pragma Elaborate (PSC.Strings);

package body PSC.Interpreter.Heap is

   Address_Limit : constant := 2 ** 47;
   --  All addresses are less than this

   Max_Generation : constant := 2 ** 15 - 2;
   Alias_Mark     : constant := Max_Generation + 1;

   type Generation_Number is range 0 .. Alias_Mark;
   --  Zero is for objects that do not come from an allocator, and Alias_Mark
   --  is for a class-wide view of an object of a specific type

   type Cell;
   type Cell_Ptr is access all Cell;

   type Cell is record
      Value      : aliased Word_Type;
      Generation : Generation_Number := 1;
      Next       : Cell_Ptr;
      Target     : Word_Type := Null_Value;
      --  For an alias, an access value that designates the actual object
   end record;
   --  A designated object in the heap.  Cells are never returned to the
   --  system, so that Generation can always be checked.  Value must come
   --  first.
   --  If the object is large, it is in the global data storage region.

   protected Free_Cells is
      procedure Get (Free : out Cell_Ptr);
      procedure Put (Unused : Cell_Ptr);
   private
      First : Cell_Ptr;
   end Free_Cells;

   protected body Free_Cells is
      procedure Get (Free : out Cell_Ptr) is
      begin
         Free := First;
         if First /= null then
            First := First.Next;
         end if;
      end Get;

      procedure Put (Unused : Cell_Ptr) is
      begin
         Unused.Next := First;
         First := Unused;
      end Put;
   end Free_Cells;

   function To_Address (Ptr : Word_Ptr) return Word_Type is
     (Word_Type (System.Storage_Elements.To_Integer (Ptr.all'Address)));

   function To_Word_Ptr is new
     Ada.Unchecked_Conversion (System.Address, Word_Ptr);

   function To_Cell is new
     Ada.Unchecked_Conversion (Word_Ptr, Cell_Ptr);
   pragma No_Strict_Aliasing (Cell_Ptr);

   function Address_Of (Acc : Word_Type) return Word_Ptr is
     (To_Word_Ptr (System.Storage_Elements.To_Address
        (System.Storage_Elements.Integer_Address (Acc mod Address_Limit))));
   --  Return the address part of a non-null access value

   function Is_Alias (Acc : Word_Type) return Boolean is
     (Acc /= Null_Value and then Acc / Address_Limit = Alias_Mark);

   function Component_Of (Wrapper : Word_Type) return Word_Ptr is
     (Virtual_To_Physical_Address (Wrapper + Large_Obj_Header_Size));
   --  Return the address of the word for the object within a class-wide object

   function Checked_Address (Acc : Word_Type) return Word_Ptr;
   --  Return the address of the designated object.  Raise Constraint_Error if
   --  Acc is null, and Program_Error if the object has been freed.

   function Checked_Address (Acc : Word_Type) return Word_Ptr is
      Result : Word_Ptr;
   begin
      if Acc = Null_Value or else Acc = 0 then
         raise Constraint_Error with "dereference of a null access value";
      end if;
      Result := Address_Of (Acc);
      if Is_Alias (Acc) then
         --  Update the class-wide view, since an assignment might have
         --  replaced the object
         Store_Word
           (Component_Of (Result.all), 0,
            Checked_Address (To_Cell (Result).Target).all);
      elsif Acc >= Address_Limit
        and then Word_Type (To_Cell (Result).Generation) /=
          Acc / Address_Limit
      then
         raise Program_Error with
           "dereference of an access value whose object has been freed";
      end if;
      return Result;
   end Checked_Address;

   --------------
   -- Builtins --
   --------------

   procedure New_Object
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func "new_object" (Val : optional Desig_Type) -> Access_Type
   pragma Export (Ada, New_Object, "_psc_heap_new_object");

   procedure Free_Object
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func "free_object" (Ptr : Access_Type)
   pragma Export (Ada, Free_Object, "_psc_heap_free_object");

   procedure Access_To
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func "access_to" (ref var Obj : optional Desig_Type) -> Access_Type
   pragma Export (Ada, Access_To, "_psc_heap_access_to");

   procedure Dereference
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func "deref" (Ptr : Access_Type) -> ref var optional Desig_Type
   pragma Export (Ada, Dereference, "_psc_heap_dereference");

   procedure Compare_Access
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func "=?" (Left, Right : optional Access_Type) -> Ordering
   pragma Export (Ada, Compare_Access, "_psc_heap_compare_access");

   procedure To_Class
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func "to_class" (Ptr : Access_Type) -> Access_Type
   --  The parameter designates an object of a specific type, or of some class
   pragma Export (Ada, To_Class, "_psc_heap_to_class");

   procedure To_Specific
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func "to_specific" (Ptr : Access_Type) -> Access_Type
   --  The parameter designates a class-wide object
   pragma Export (Ada, To_Specific, "_psc_heap_to_specific");

   function Designated_Type (Access_Type : Non_Op_Map_Type_Ptr)
     return Type_Descriptor_Ptr is
     (Access_Type.Parameters (1).Data.Type_Desc);

   -------------
   -- Aliases --
   -------------

   type Alias_Key is record
      Target : Word_Type;
      View   : Type_Descriptor_Ptr;
   end record;

   function Hash (Key : Alias_Key) return Ada.Containers.Hash_Type is
     (Ada.Containers.Hash_Type'Mod
        (Key.Target / 8 + Word_Type (Key.View.Index) * 7919));

   package Alias_Maps is new Ada.Containers.Hashed_Maps
     (Key_Type        => Alias_Key,
      Element_Type    => Cell_Ptr,
      Hash            => Hash,
      Equivalent_Keys => "=");

   protected Aliases is
      procedure Get (Key : Alias_Key; Alias : out Cell_Ptr);
      --  Return the alias for Key.  Its value is not set up if it is new.
   private
      Map : Alias_Maps.Map;
   end Aliases;

   protected body Aliases is
      procedure Get (Key : Alias_Key; Alias : out Cell_Ptr) is
         Pos : constant Alias_Maps.Cursor := Map.Find (Key);
      begin
         if Alias_Maps.Has_Element (Pos) then
            Alias := Alias_Maps.Element (Pos);
         else
            Alias := new Cell'
              (Value      => Null_Value,
               Generation => Alias_Mark,
               Next       => null,
               Target     => Key.Target);
            Map.Insert (Key, Alias);
         end if;
      end Get;
   end Aliases;

   function Specific_Access (Acc : Word_Type) return Word_Type is
   --  Acc is not null, and it designates an object of a tagged type or class.
   --  Return an access value that designates the object without its class-wide
   --  view.
      Obj : Word_Ptr;
   begin
      if Is_Alias (Acc) then
         return To_Cell (Address_Of (Acc)).Target;
      end if;
      Obj := Checked_Address (Acc);
      if Is_Large_Null (Obj.all) then
         raise Constraint_Error with
           "conversion of an access value whose object is not initialized";
      elsif Large_Obj_Type_Desc (Obj.all).Is_Polymorphic then
         return To_Address (Component_Of (Obj.all));
      else
         return Acc;
      end if;
   end Specific_Access;

   function Specific_Object (Acc : Word_Type) return Word_Ptr is
   begin
      if Acc = Null_Value or else Acc = 0 then
         raise Constraint_Error with "dereference of a null access value";
      end if;
      return Checked_Address (Specific_Access (Acc));
   end Specific_Object;

   function Class_View (Specific, Class : Type_Descriptor_Ptr)
     return Type_Descriptor_Ptr is
      View : Type_Descriptor_Ptr :=
        View_As_Interface
          (Type_Descriptor_Ops.Skip_Over_Op_Map (Specific),
           Type_Descriptor_Ops.Skip_Over_Op_Map (Class));
   begin
      if View = null then
         View := Specific.Corresponding_Polymorphic_Type_Desc;
      end if;
      if View = null then
         raise Program_Error with
           "no class-wide view of " & PSC.Strings.To_String (Specific.Name);
      end if;
      return View;
   end Class_View;

   function Class_Access
     (Context : in out Exec_Context;
      Acc     : Word_Type;
      Class   : Type_Descriptor_Ptr) return Word_Type is
   --  Return an access value for the class-wide view of the object that is
   --  designated by Acc
      Target : constant Word_Type := Specific_Access (Acc);
      Obj    : constant Word_Type := Checked_Address (Target).all;
      View   : Type_Descriptor_Ptr;
      Alias  : Cell_Ptr;
   begin
      if Is_Large_Null (Obj) then
         raise Constraint_Error with
           "conversion of an access value whose object is not initialized";
      end if;
      View := Class_View (Large_Obj_Type_Desc (Obj), Class);
      if Target /= Acc and then not Is_Alias (Acc)
        and then Large_Obj_Type_Desc (Checked_Address (Acc).all) = View
      then
         return Acc;  --  This has the right view already
      end if;
      Aliases.Get ((Target, View), Alias);
      if Alias.Value = Null_Value then
         Alias.Value := Obj;
         Create_Polymorphic_Obj
           (Context, Global_Data_Stg_Rgn, Alias.Value'Access, View);
      end if;
      return To_Address (Alias.Value'Access)
        + Word_Type'(Alias_Mark) * Address_Limit;
   end Class_Access;

   procedure To_Class
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Acc : constant Word_Type := Fetch_Word (Params, 1);
   begin
      Store_Word
        (Params, 0,
         (if Acc = Null_Value or else Acc = 0 then Null_Value
          else Class_Access (Context, Acc, Designated_Type (Static_Link))));
   end To_Class;

   procedure To_Specific
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Acc    : Word_Type := Fetch_Word (Params, 1);
      Desig  : constant Non_Op_Map_Type_Ptr :=
        Type_Descriptor_Ops.Skip_Over_Op_Map (Designated_Type (Static_Link));
      Actual : Non_Op_Map_Type_Ptr;
   begin
      if Acc = Null_Value or else Acc = 0 then
         Store_Word (Params, 0, Null_Value);
         return;
      end if;
      Acc := Specific_Access (Acc);
      Actual := Type_Descriptor_Ops.Skip_Over_Op_Map
        (Large_Obj_Type_Desc (Checked_Address (Acc).all));
      while Actual /= Desig loop
         Actual := Actual.Parent_Type;
         if Actual = null then
            raise Constraint_Error with "tag check failed";
         end if;
      end loop;
      Store_Word (Params, 0, Acc);
   end To_Specific;

   procedure New_Object
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Desig : constant Type_Descriptor_Ptr := Designated_Type (Static_Link);
      Val : constant Word_Type := Fetch_Word (Params, 1);
      Ptr : Cell_Ptr;
   begin
      Free_Cells.Get (Ptr);
      if Ptr = null then
         Ptr := new Cell;
      end if;
      Ptr.Value :=
        (if Is_Small (Desig) then Val
         elsif Is_Null_Value (Val, Desig)
         then Null_For_Stg_Rgn (Global_Data_Stg_Rgn)
         else Copy_Object
           (Context, Desig, Val,
            Stg_Rgn_Of => Null_For_Stg_Rgn (Global_Data_Stg_Rgn)));
      if not Is_Small (Desig) then
         Finalization.Register_Allocated (Context, Ptr.Value'Access);
         if Type_Descriptor_Ops.Skip_Over_Op_Map (Desig).Type_Kind =
             Normal_Kind
           and then not Desig.Is_Polymorphic
         then
            --  RM 4.8 (6/3)
            Finalization.Mark_Constrained (Ptr.Value);
         end if;
      end if;
      Store_Word
        (Params, 0, To_Address (Ptr.Value'Access)
           + Word_Type (Ptr.Generation) * Address_Limit);
      if Tasking.In_Use then
         Tasking.Activate_New (Context);
      end if;
   end New_Object;

   procedure Free_Object
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Acc : constant Word_Type := Fetch_Word (Params, 0);
      Desig : constant Type_Descriptor_Ptr := Designated_Type (Static_Link);
   begin
      if Acc = Null_Value or else Acc = 0 then
         return;
      end if;
      declare
         Actual : constant Word_Type :=
           (if Is_Alias (Acc) then Specific_Access (Acc) else Acc);
         Ptr : constant Cell_Ptr := To_Cell (Checked_Address (Actual));
      begin
         if Actual < Address_Limit then
            --  Not from an allocator, which is erroneous
            raise Program_Error with "the object to free is not in the heap";
         end if;
         if not Is_Small (Desig)
           and then not Is_Null_Value (Ptr.Value, Desig)
         then
            Finalization.Unregister (Ptr.Value'Access);
            Finalization.Finalize_Object (Context, Ptr.Value'Access);
            Release_Large_Obj
              ((if Is_Alias (Acc) then Large_Obj_Type_Desc (Ptr.Value)
                else Desig),
               Ptr.Value, Context.Server_Index);
         end if;
         Ptr.Value := Null_Value;
         Ptr.Generation :=
           (if Ptr.Generation = Max_Generation then 1
            else Ptr.Generation + 1);
         Free_Cells.Put (Ptr);
      end;
   end Free_Object;

   procedure Access_To
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Desig  : constant Type_Descriptor_Ptr := Designated_Type (Static_Link);
      Result : constant Word_Type := To_Address (Fetch_Word_Ptr (Params, 1));
   begin
      --  The parameter for a class-wide type might be an object of a specific
      --  type (see Suppress_Class_Wide_View in PSC.Trees.Semantics.Dynamic)
      Store_Word
        (Params, 0,
         (if Desig.Is_Polymorphic
          then Class_Access (Context, Result, Desig) else Result));
   end Access_To;

   procedure Dereference
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
   begin
      Store_Word_Ptr (Params, 0, Checked_Address (Fetch_Word (Params, 1)));
   end Dereference;

   procedure Compare_Access
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Desig : constant Type_Descriptor_Ptr := Designated_Type (Static_Link);

      function Address_Part (Acc : Word_Type) return Word_Type is
        (if Acc = Null_Value or else Acc = 0 then 0
         elsif Desig.Is_Polymorphic then Specific_Access (Acc)
           mod Address_Limit
         else Acc mod Address_Limit);
      Left  : constant Word_Type := Address_Part (Fetch_Word (Params, 1));
      Right : constant Word_Type := Address_Part (Fetch_Word (Params, 2));
   begin
      Store_Word
        (Params, 0,
         Ordering'Pos
           (if Left = Right then Equal
            elsif Left < Right then Less
            else Greater));
   end Compare_Access;

   procedure Address_Of
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   pragma Export (Ada, Address_Of, "_psc_heap_address_of");
   --  func "address_of" (ref var Obj : Desig_Type) -> Integer

   procedure Address_Of
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
   begin
      Store_Word (Params, 0, To_Address (Fetch_Word_Ptr (Params, 1)));
   end Address_Of;

   procedure Same_Word
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   pragma Export (Ada, Same_Word, "_psc_same_word");
   --  func Same_Word (Value : Source) -> Target
   --  Used for unchecked conversions between types that take one word

   procedure Same_Word
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
   begin
      Store_Word (Params, 0, Fetch_Word (Params, 1));
   end Same_Word;

   use PSC.Strings;
begin
   Builtins.Register_Builtin
     (String_Lookup ("#same_word"), Same_Word'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#heap_address_of"), Address_Of'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#heap_new_object"), New_Object'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#heap_free_object"), Free_Object'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#heap_access_to"), Access_To'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#heap_dereference"), Dereference'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#heap_to_class"), To_Class'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#heap_to_specific"), To_Specific'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#heap_compare_access"), Compare_Access'Access);
end PSC.Interpreter.Heap;
