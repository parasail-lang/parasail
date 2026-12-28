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

with System;
with Interfaces.C;            use Interfaces;

with PSC.Univ_Integers;
with PSC.Interpreter.Builtins;
with PSC.Messages;
with PSC.Strings;
with PSC.Univ_Strings;
with Ada.Strings.Fixed;
with Ada.Text_IO;             use Ada.Text_IO;
with Ada.Unchecked_Deallocation;
with Ada.Unchecked_Conversion;
pragma Elaborate (PSC.Interpreter.Builtins);
pragma Elaborate (PSC.Strings);
pragma Elaborate (Ada.Text_IO);
with PSC.Interpreter.Finalization;
package body PSC.Interpreter.Ada202x_Builtins is
   --  Package providing support for builtin Ada202x operations

   Debug_Access_Types : constant Boolean := True;

   procedure Bool_From_Univ
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
      --  "from_univ"(Univ_Enumeration) -> Boolean
   pragma Export (Ada, Bool_From_Univ, "_psc_ada202x_bool_from_univ");

   procedure Bool_To_Univ
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
      --  "to_univ"(Boolean) -> Univ_Enumeration
   pragma Export (Ada, Bool_To_Univ, "_psc_ada202x_bool_to_univ");

   procedure Structural_Compare
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
      --  "=?"(T, T) -> Ordering, for a composite type T
   pragma Export (Ada, Structural_Compare, "_psc_structural_compare");

   --------

   procedure Raise_Exception_Occurrence
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   pragma Export (Ada, Raise_Exception_Occurrence,
     "_psc_raise_exception_occurrence");
      --  func Raise_Exception_Occurrence(Exception_Type'Class)

   procedure Exception_Name
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   pragma Export (Ada, Exception_Name,
     "_psc_exception_name");
      --  func Exception_Name(Exception_Type'Class) return String

   --------

   procedure Allocate_From_Pool
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
      --  func Allocate
      --    (Pool : in out Storage_Pool'Class;
      --     Val : Desig_Type)
      --    return Access_Type is ...
   pragma Export (Ada, Allocate_From_Pool, "_psc_allocate_from_pool");

   procedure Tick_Access
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
      --  func Tick_Access (Ali : in out Aliased_Obj) return Acc
   pragma Export (Ada, Tick_Access, "_psc_tick_access");

   procedure Deref_Var
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
      --  func Deref (Acc)
      --    return aliased in out Aliased_Obj is ...
   pragma Export (Ada, Deref_Var, "_psc_deref_var");

   procedure Deref_Const
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
      --  func Deref_Const (Acc)
      --    return Aliased_Obj is ...
   pragma Export (Ada, Deref_Const, "_psc_deref_const");

   ------------------------

   procedure Atomic_Set_Value
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   pragma Export (Ada, Atomic_Set_Value, "_psc_atomic_set_value");

   procedure Atomic_Value
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   pragma Export (Ada, Atomic_Value, "_psc_atomic_value");

   procedure Atomic_Exchange
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   pragma Export (Ada, Atomic_Exchange,
     "_psc_atomic_exchange");

   procedure Atomic_Compare_And_Exchange
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   pragma Export (Ada, Atomic_Compare_And_Exchange,
     "_psc_atomic_compare_and_exchange");

   procedure Atomic_Fetch_And_Add
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   pragma Export (Ada, Atomic_Fetch_And_Add, "_psc_atomic_fetch_and_add");

   procedure Atomic_Object_Exchange
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   pragma Export (Ada, Atomic_Object_Exchange,
     "_psc_atomic_object_exchange");

   procedure Atomic_Object_Compare_And_Exchange
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   pragma Export (Ada, Atomic_Object_Compare_And_Exchange,
     "_psc_atomic_object_compare_and_exchange");

   ------------------------

   True_Index : Strings.U_String_Index :=
     Strings.Index (Strings.String_Lookup ("#True"));

   False_Index : Strings.U_String_Index :=
     Strings.Index (Strings.String_Lookup ("#False"));

   procedure Bool_From_Univ
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
      --  "from_univ"(Univ_Enumeration) -> Boolean
      Index : constant Strings.U_String_Index :=
        Strings.Index (To_U_String (Fetch_Word (Params, 1)));
      Result : Boolean := False;
      use type Strings.U_String_Index;
   begin
      --  Determine boolean value from index of enumeration literal
      if Index = True_Index then
         Result := True;
      elsif Index = False_Index then
         Result := False;
      else
         Messages.Put_Error
           ("Boolean literal must be #True or #False" &
            ", value = " &
            Strings.To_String (Strings.To_U_String (Index)),
            Src_Pos => Execution_Source_Pos);
         pragma Assert (False);
         null;
      end if;

      Store_Word (Params, 0, Boolean'Pos (Result));
   end Bool_From_Univ;

   procedure Bool_To_Univ
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
      --  "to_univ"(Boolean) -> Univ_Enumeration
      Bool_Pos : constant Word_Type := Fetch_Word (Params, 1);
      Val : constant Boolean := Boolean'Val (Bool_Pos);
      Result : Strings.U_String_Index;
   begin
      --  Determine univ-enum value given boolean value
      if Val then
         Result := True_Index;
      else
         Result := False_Index;
      end if;
      Store_Word (Params, 0, Word_Type (Result));
   end Bool_To_Univ;

   ------------------------

   procedure Raise_Exception_Occurrence
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
      --  func Raise_Exception_Occurrence(Exception_Type'Class)
      --  TBD: Perhaps should be "var" parameter because it is moved to
      --       handler's stg rgn

      --  Make a copy so can be set to null after moved to handler's stg rgn.
      Excep_Obj : Word_Type := Fetch_Word (Params, 0);
   begin
      --  Just call the routine in the main interpreter
      Interpreter.Raise_Exception_Occurrence
        (Context, Excep_Obj);
   end Raise_Exception_Occurrence;

   generic
      with function Less (Left, Right : Word_Type) return Boolean;
   procedure Generic_Check_Range
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func "check_range" (Value, First, Last : T) return T
   --  Return Value, or raise Constraint_Error if not in First .. Last

   procedure Generic_Check_Range
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Value : constant Word_Type := Fetch_Word (Params, 1);
   begin
      if Less (Value, Fetch_Word (Params, 2))
        or else Less (Fetch_Word (Params, 3), Value)
      then
         raise Constraint_Error with "value is not in range";
      end if;
      Store_Word (Params, 0, Value);
   end Generic_Check_Range;

   generic
      with function Less (Left, Right : Word_Type) return Boolean;
   procedure Generic_Check_Last
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func "check_last" (Last, First, Low, High : T) return T
   --  Return Last, or raise Constraint_Error if First .. Last is not a null
   --  range, and not within Low .. High

   procedure Generic_Check_Last
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Last : constant Word_Type := Fetch_Word (Params, 1);
      First : constant Word_Type := Fetch_Word (Params, 2);
   begin
      if not Less (Last, First)
        and then (Less (First, Fetch_Word (Params, 3))
                  or else Less (Fetch_Word (Params, 4), Last))
      then
         raise Constraint_Error with
           "bounds are not in the range of the subtype";
      end if;
      Store_Word (Params, 0, Last);
   end Generic_Check_Last;

   function To_Univ is new Ada.Unchecked_Conversion
     (Word_Type, Univ_Integers.Univ_Integer);
   function To_Word is new Ada.Unchecked_Conversion
     (Univ_Integers.Univ_Integer, Word_Type);

   function Modular_Less (Left, Right : Word_Type) return Boolean is
     (Univ_Integers."<" (To_Univ (Left), To_Univ (Right)));
   --  Values of 2 ** 62 or more might not be represented by their own word

   function Real_Less (Left, Right : Word_Type) return Boolean is
     (To_Univ_Real (Left) < To_Univ_Real (Right));

   procedure Check_Range is new Generic_Check_Range ("<");
   pragma Export (Ada, Check_Range, "_psc_check_range");
   procedure Check_Modular_Range is new Generic_Check_Range (Modular_Less);
   pragma Export (Ada, Check_Modular_Range, "_psc_check_modular_range");
   procedure Check_Real_Range is new Generic_Check_Range (Real_Less);
   pragma Export (Ada, Check_Real_Range, "_psc_check_real_range");

   procedure Check_Last is new Generic_Check_Last ("<");
   pragma Export (Ada, Check_Last, "_psc_check_last");
   procedure Check_Modular_Last is new Generic_Check_Last (Modular_Less);
   pragma Export (Ada, Check_Modular_Last, "_psc_check_modular_last");
   procedure Check_Real_Last is new Generic_Check_Last (Real_Less);
   pragma Export (Ada, Check_Real_Last, "_psc_check_real_last");

   procedure Range_Length
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   pragma Export (Ada, Range_Length, "_psc_range_length");
   procedure Range_Length
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
   --  func "range_length" (First, Last : T) return Univ_Integer
      First : constant Word_Type := Fetch_Word (Params, 1);
      Last : constant Word_Type := Fetch_Word (Params, 2);
   begin
      Store_Word
        (Params, 0, (if Last < First then Word_Type'(0)
         else Word_Type'(Last - First) + Word_Type'(1)));
   end Range_Length;


   procedure Modular_Range_Length
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   pragma Export (Ada, Modular_Range_Length, "_psc_modular_range_length");
   procedure Modular_Range_Length
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
   --  func "range_length" (First, Last : Modular) return Univ_Integer
      use Univ_Integers;
      First : constant Univ_Integer := To_Univ (Fetch_Word (Params, 1));
      Last : constant Univ_Integer := To_Univ (Fetch_Word (Params, 2));
   begin
      Store_Word
        (Params, 0,
         To_Word (if Last < First then Zero else Last - First + One));
   end Modular_Range_Length;


   generic
      with function Combine (Left, Right : Unsigned_Word_Type)
        return Unsigned_Word_Type;
   procedure Univ_Bit_Op
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Bit_Op (Left, Right : Univ_Integer) return Univ_Integer
   --  The parameters are in the range 0 .. 2 ** 64 - 1

   procedure Univ_Bit_Op
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      use Univ_Integers;
   begin
      Store_Word
        (Params, 0,
         To_Word (From_Unsigned_Word (Combine
           (To_Unsigned_Word (To_Univ (Fetch_Word (Params, 1))),
            To_Unsigned_Word (To_Univ (Fetch_Word (Params, 2)))))));
   end Univ_Bit_Op;

   procedure Univ_Bit_And is new Univ_Bit_Op ("and");
   pragma Export (Ada, Univ_Bit_And, "_psc_univ_bit_and");
   procedure Univ_Bit_Or  is new Univ_Bit_Op ("or");
   pragma Export (Ada, Univ_Bit_Or, "_psc_univ_bit_or");
   procedure Univ_Bit_Xor is new Univ_Bit_Op ("xor");
   pragma Export (Ada, Univ_Bit_Xor, "_psc_univ_bit_xor");

   procedure Boolean_Combine
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   pragma Export (Ada, Boolean_Combine, "_psc_boolean_combine");
   procedure Boolean_Combine
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
   --  func Combine (Op : Univ_Integer; Left, Right : Component_Type)
   --    return Component_Type
      Left : constant Boolean := Fetch_Word (Params, 2) /= 0;
      Right : constant Boolean := Fetch_Word (Params, 3) /= 0;
   begin
      Store_Word
        (Params, 0,
         Boolean'Pos
           (case Fetch_Word (Params, 1) is
               when 1 => Left and Right,
               when 2 => Left or Right,
               when 3 => Left xor Right,
               when others => not Left));
   end Boolean_Combine;


   procedure Strict_Ada_Check_Failed
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   pragma Export (Ada, Strict_Ada_Check_Failed, "_psc_strict_ada_check_failed");
   procedure Strict_Ada_Check_Failed
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
   --  procedure Check_Failed (Msg : Univ_String)
   --  Raise Constraint_Error if some unit is in strict Ada
   begin
      if Strict_Ada_Checks then
         raise Constraint_Error with Word_To_String (Fetch_Word (Params, 0));
      end if;
   end Strict_Ada_Check_Failed;


   procedure Strict_Ada_Growth_Check
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   pragma Export (Ada, Strict_Ada_Growth_Check, "_psc_strict_ada_growth_check");
   procedure Strict_Ada_Growth_Check
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
   --  procedure "growth_check" (Msg : Univ_String)
   --  Raise Constraint_Error if some unit is in strict Ada and the main
   --  procedure has been started
   begin
      if Main_Has_Started then
         Strict_Ada_Check_Failed (Context, Params, Static_Link);
      end if;
   end Strict_Ada_Growth_Check;


   procedure Exception_Name
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
      --  func Exception_Name(Exception_Type'Class) return String
      Excep_Obj : aliased Word_Type := Fetch_Word (Params, 1);
      Excep_Type_Desc : Type_Descriptor_Ptr :=
        Large_Obj_Type_Desc (Excep_Obj);
   begin
      if Excep_Type_Desc.Is_Polymorphic then
         Excep_Type_Desc := Excep_Type_Desc.Root_Type_Desc;
      end if;
      Store_Word (Params, 0,
        Univ_Strings.To_Word_Type (Univ_Strings.From_U_String
          (Excep_Type_Desc.Name, Fetch_Word (Params, 0))));
   end Exception_Name;

   ------------------------

   --  Start with 1024 proxies in the region.
   --  This is doubled each time we run out of proxies.
   Initial_Proxy_Table_Last : constant Proxy_Index := 2 ** 10 - 1;

   function To_Proxy_Tab_Ptr is new Ada.Unchecked_Conversion
     (Word_Type, Proxy_Table_Ptr);

   function From_Proxy_Tab_Ptr is new Ada.Unchecked_Conversion
     (Proxy_Table_Ptr, Word_Type);

   function To_Proxy_Self_Access is new Ada.Unchecked_Conversion
     (Proxy_Self_Rec, Word_Type);

   function To_Proxy_Self_Rec is new Ada.Unchecked_Conversion
     (Word_Type, Proxy_Self_Rec);

   function Extract_Proxy_Index (Acc_Val : Word_Type) return Proxy_Index;
   --  Extract proxy index from an access value

   function Extract_Proxy_Index (Acc_Val : Word_Type) return Proxy_Index is
   begin
      return To_Proxy_Self_Rec (Acc_Val).Proxy_Ix;
   end Extract_Proxy_Index;

   function Extract_Stg_Rgn_Index (Acc_Val : Word_Type) return Stg_Rgn_Index;
   --  Extract stg rgn index from an access value

   function Extract_Stg_Rgn_Index (Acc_Val : Word_Type) return Stg_Rgn_Index is
   begin
      return To_Proxy_Self_Rec (Acc_Val).Stg_Rgn_Ix;
   end Extract_Stg_Rgn_Index;

   procedure Allocate_Proxy_Table
     (Shared_Rgn : Stg_Rgn_Ptr;
      Table_Last : Proxy_Index;
      Server_Index : Thread_Server_Index);
   --  Allocate proxy table from given region.
   --  Update both Shared_Rgn.Proxy_Table and <unshared_rgn>.Proxy_Table.
   --  Caller should release prior Proxy_Table, if any, after return.
   --  Caller should acquire lock on Shared_Rgn.

   procedure Allocate_Proxy_Table
     (Shared_Rgn : Stg_Rgn_Ptr;
      Table_Last : Proxy_Index;
      Server_Index : Thread_Server_Index) is

      subtype Constrained_Proxy_Tab is Proxy_Table_Rec (Table_Last);

      Proxy_Tab_Size_In_Words : constant Offset_Within_Chunk :=
        To_Size_In_Words (Constrained_Proxy_Tab'Size);

      Proxy_Tab_Addr : Object_Virtual_Address;
   begin
      if Debug_Access_Types then
         Put_Line ("Allocate_Proxy_Table of size " &
           Proxy_Tab_Size_In_Words'Img);
      end if;
      if Proxy_Tab_Size_In_Words <= Offset_Within_Area'Last then
         --  Allocate from region itself
         Allocate_From_Unshared_Stg_Rgn
           (Stg_Rgn => Shared_Rgn,
            Size_In_Words => Proxy_Tab_Size_In_Words,
            Obj_Addr => Proxy_Tab_Addr,
            Server_Index => Server_Index);

      else
         --  If Proxy table too big, use system allocator.
         --  TBF: Should we free the table when storage region is re-used,
         --       or put on a separate free list of such tables?
         Proxy_Tab_Addr :=
           From_Proxy_Tab_Ptr (Proxy_Table_Ptr'(new Constrained_Proxy_Tab));
      end if;

      declare
         --  Default-initialize the allocated space
         Const_Addr : constant Word_Ptr :=
                        Virtual_To_Physical_Address (Proxy_Tab_Addr);
         pragma Warnings (Off); --  default init wanted
         Allocated_Info : aliased Constrained_Proxy_Tab;
         for Allocated_Info'Address use Const_Addr.all'Address;
         pragma Warnings (On);
      begin
         --  Store new proxy table in shared part of region
         Shared_Rgn.Proxy_Table := To_Proxy_Tab_Ptr (Proxy_Tab_Addr);
         --  and in unshared part as well.
         Stg_Rgn_Table (Shared_Rgn.Index).Proxy_Table :=
           Shared_Rgn.Proxy_Table;
      end;
   end Allocate_Proxy_Table;

   procedure Free_Proxy_Table is
     new Ada.Unchecked_Deallocation (Proxy_Table_Rec, Proxy_Table_Ptr);

   procedure Expand_Proxy_Table
     (Shared_Rgn : Stg_Rgn_Ptr; Server_Index : Thread_Server_Index);
   --  Make sure the Proxy_Table has at least one available proxy id in it.
   --  Requires that caller has already acquired a lock on the region.

   procedure Expand_Proxy_Table
     (Shared_Rgn : Stg_Rgn_Ptr; Server_Index : Thread_Server_Index) is
   begin
      if Shared_Rgn.Proxy_Table = null then
         --  Very first proxy; allocate table.
         Allocate_Proxy_Table
           (Shared_Rgn => Shared_Rgn,
            Table_Last => Initial_Proxy_Table_Last,
            Server_Index => Server_Index);
         --  Initialize to empty.
         Shared_Rgn.Proxy_Table.Proxies := (others => Null_Virtual_Address);
      elsif Shared_Rgn.Proxy_Table.Next_Proxy >
        Shared_Rgn.Proxy_Table.Table_Last
      then
         --  Need to expand proxy table; double its size.
         declare
            Old_Table : Proxy_Table_Ptr := Shared_Rgn.Proxy_Table;
            New_Last : Proxy_Index := Old_Table.Table_Last * 2 + 1;
            Old_Table_As_Obj : constant Word_Type :=
              From_Proxy_Tab_Ptr (Old_Table);
         begin
            Allocate_Proxy_Table
              (Shared_Rgn => Shared_Rgn,
               Table_Last => New_Last,
               Server_Index => Server_Index);

            --  Initialize to copy of old table, followed by zeroes
            Shared_Rgn.Proxy_Table.Proxies (0 .. Old_Table.Table_Last) :=
              Old_Table.Proxies;
            Shared_Rgn.Proxy_Table.Proxies
              (Old_Table.Table_Last + 1 ..  New_Last) :=
                (others => Null_Virtual_Address);

            --  Free up old table, after filling in size
            if Old_Table.all'Size < Word_Type'Size * Offset_Within_Area'Last
            then
               Set_Large_Obj_Size
                 (Large_Obj_Addr => Old_Table_As_Obj,
                  Size => To_Size_In_Words (Old_Table.all'Size));

               Deallocate_From_Unshared_Stg_Rgn
                 (Shared_Rgn, Old_Table_As_Obj, Server_Index);
            else
               --  If size > max chunk, then use unchecked deallocation.
               Free_Proxy_Table (Old_Table);
            end if;
         end;
      end if;
   end Expand_Proxy_Table;

   type Get_Proxy_Id_Action is new Stg_Rgn_Action_Type with record
      Result : Word_Type := 0;
   end record;

   procedure Do_Stg_Rgn_Action
     (Act : in out Get_Proxy_Id_Action;
      Shared_Rgn : Stg_Rgn_Ptr;
      Server_Index : Thread_Server_Index);
   --  Define the action to be performed to get an available proxy ID

   procedure Do_Stg_Rgn_Action
     (Act : in out Get_Proxy_Id_Action;
      Shared_Rgn : Stg_Rgn_Ptr;
      Server_Index : Thread_Server_Index) is
      --  Algorithm
      --  Look for a proxy on the free list.
      --  If found, copy its proxy id, and deallocate it.
      --  If not found, bump the "last proxy" index, and if
      --  necessary, double the size of the proxy table.
      --  TBF: Allocate some of the proxy range to the unshared table.

      Proxy_Obj : constant Word_Type := Shared_Rgn.Free_Proxies;
   begin
      if Proxy_Obj /= 0 then
         --  Follow the chain of free proxies
         Shared_Rgn.Free_Proxies :=
           Fetch_Word (Proxy_Obj + Aliased_Obj_Payload_Offset);

         --  Get the "self" proxy index
         Act.Result := Fetch_Word (Proxy_Obj + Aliased_Obj_Self_Offset);

         --  Null out the slot in the table
         Shared_Rgn.Proxy_Table.Proxies
           (Extract_Proxy_Index (Act.Result)) := Null_Virtual_Address;

         --  Free the proxy object, since we don't need it
         --  as the caller already has an aliased object.
         Deallocate_From_Unshared_Stg_Rgn
           (Shared_Rgn, Proxy_Obj, Server_Index);

         return;
      end if;

      Expand_Proxy_Table (Shared_Rgn, Server_Index);

      declare
         Proxy_Ix : constant Proxy_Index := Shared_Rgn.Proxy_Table.Next_Proxy;
      begin
         --  Return self access based on next proxy index, and bump it.
         Act.Result :=
           To_Proxy_Self_Access
             ((Proxy_Ix => Proxy_Ix,
               Proxy_Gen_Num => 1,
               Stg_Rgn_Ix => Shared_Rgn.Index,
               Stg_Rgn_Gen_Num => Shared_Rgn.Gen_Num));

         Shared_Rgn.Proxy_Table.Next_Proxy := Proxy_Ix + 1;
      end;

   end Do_Stg_Rgn_Action;

   function Get_Available_Proxy_Id
     (Context : in out Exec_Context;
      Aliased_Obj_Stg_Rgn : Stg_Rgn_Ptr)
     return Word_Type;
   --  Get an available proxy index for specified region.

   function Get_Available_Proxy_Id
     (Context : in out Exec_Context;
      Aliased_Obj_Stg_Rgn : Stg_Rgn_Ptr)
     return Word_Type is
   begin
      if Aliased_Obj_Stg_Rgn.Owning_Server = Context.Server_Index then
         --  Look for a free proxy in the unshared part of stg rgn
         declare
            Proxy_Obj : constant Word_Type :=
              Aliased_Obj_Stg_Rgn.Free_Proxies;
            Result : Word_Type;
         begin
            if Proxy_Obj /= 0 then
               --  Follow the chain of free proxies
               Aliased_Obj_Stg_Rgn.Free_Proxies :=
                 Fetch_Word (Proxy_Obj + Aliased_Obj_Payload_Offset);

               --  Get the "self" proxy index
               Result := Fetch_Word (Proxy_Obj + Aliased_Obj_Self_Offset);

               --  Set it to zero so it will be freed normally.
               Store_Word (Proxy_Obj + Aliased_Obj_Self_Offset, 0);

               --  Null out the slot in the table
               Aliased_Obj_Stg_Rgn.Proxy_Table.Proxies
                 (Extract_Proxy_Index (Result)) := Null_Virtual_Address;

               --  Free the proxy object, since we don't need it
               --  as the caller already has an aliased object.
               Deallocate_From_Stg_Rgn
                 (Aliased_Obj_Stg_Rgn, Proxy_Obj, Context.Server_Index);

               return Result;
            end if;
         end;
      end if;

      --  Look in the shared part, and if necessary, allocate
      --  a completely new proxy id.

      declare
         Action : Get_Proxy_Id_Action;
      begin
         --  Invoke the action on the shared stg rgn
         Invoke_Shared_Stg_Rgn_Action
           (Aliased_Obj_Stg_Rgn.Shared_Part, Action, Context.Server_Index);

         --  Return the resulting proxy index
         return Action.Result;
      end;
   end Get_Available_Proxy_Id;

   type Get_Aliased_Obj_Action is new Stg_Rgn_Action_Type with record
      Result : Word_Type := 0;
   end record;

   procedure Do_Stg_Rgn_Action
     (Act : in out Get_Aliased_Obj_Action;
      Shared_Rgn : Stg_Rgn_Ptr;
      Server_Index : Thread_Server_Index);
   --  Define the action to be performed to get an aliased object

   procedure Do_Stg_Rgn_Action
     (Act : in out Get_Aliased_Obj_Action;
      Shared_Rgn : Stg_Rgn_Ptr;
      Server_Index : Thread_Server_Index) is

      Result : Word_Type := Shared_Rgn.Free_Proxies;
   begin
      --  Algorithm
      --  Look for a proxy on the free list.
      --  If found, return it.
      --  If not found, bump the "last proxy" index, and if
      --  necessary, double the size of the proxy table.
      --  TBF: Allocate some of the proxy range to the unshared table.
      --  Allocate an object and fill in the header
      if Result /= 0 then
         --  Follow the chain of free proxies
         Shared_Rgn.Free_Proxies :=
           Fetch_Word (Result + Aliased_Obj_Payload_Offset);

         Act.Result := Result;
         return;
      end if;

      --  Make sure we have at least one available proxy id
      Expand_Proxy_Table (Shared_Rgn, Server_Index);

      --  Allocate an aliased obj out of the Shared_Rgn
      Allocate_From_Unshared_Stg_Rgn
        (Stg_Rgn => Shared_Rgn,
         Size_In_Words => Aliased_Obj_Size_In_Words,
         Obj_Addr => Result,
         Server_Index => Server_Index);

      declare
         --  Get the new proxy index
         Proxy_Ix : constant Proxy_Index := Shared_Rgn.Proxy_Table.Next_Proxy;
      begin
         --  Fill in the proxy self access
         Store_Word (Result + Aliased_Obj_Self_Offset,
           To_Proxy_Self_Access
             ((Proxy_Ix => Proxy_Ix,
               Proxy_Gen_Num => 1,
               Stg_Rgn_Ix => Shared_Rgn.Index,
               Stg_Rgn_Gen_Num => Shared_Rgn.Gen_Num)));

         --  Fill in the proxy table
         Shared_Rgn.Proxy_Table.Proxies (Proxy_Ix) := Result;

         --  Bump the proxy id
         Shared_Rgn.Proxy_Table.Next_Proxy := Proxy_Ix + 1;

         --  Return the result in the Action object.
         Act.Result := Result;
      end;
   end Do_Stg_Rgn_Action;

   function Get_New_Aliased_Obj
     (Context : in out Exec_Context;
      Pool_Stg_Rgn : Stg_Rgn_Ptr;
      Aliased_Obj_Type : Type_Descriptor_Ptr)
     return Word_Type;
   --    Find/Create an aliased object in the same stg rgn as the Pool,
   --    initialize its self pointer to its index in the proxy table,
   --    initialize its type to the given Aliased_Obj_Type, and the
   --    Self field to the proxy index.

   function Get_New_Aliased_Obj
     (Context : in out Exec_Context;
      Pool_Stg_Rgn : Stg_Rgn_Ptr;
      Aliased_Obj_Type : Type_Descriptor_Ptr)
     return Word_Type is
      Result : Word_Type := 0;
   begin
      if Pool_Stg_Rgn.Owning_Server = Context.Server_Index then
         --  Look for a free proxy in the unshared part of stg rgn
         Result := Pool_Stg_Rgn.Free_Proxies;
      end if;

      if Result /= 0 then
         --  Follow the chain of free proxies
         Pool_Stg_Rgn.Free_Proxies :=
           Fetch_Word (Result + Aliased_Obj_Payload_Offset);

      else
         --  Look in the shared part, and if necessary, allocate
         --  a completely new aliased object.

         declare
            Action : Get_Aliased_Obj_Action;
         begin
            --  Invoke the action on the shared stg rgn
            Invoke_Shared_Stg_Rgn_Action
              (Pool_Stg_Rgn.Shared_Part, Action, Context.Server_Index);

            --  Get the returned object
            Result := Action.Result;
         end;
      end if;

      --  Fill in the type.
      Set_Large_Obj_Type_Info (Result, Aliased_Obj_Type.Index);

      --  Zero out the payload.
      Store_Word
        (Result + Aliased_Obj_Payload_Offset, Null_Virtual_Address);

      return Result;
   end Get_New_Aliased_Obj;

   function Get_Aliased_Obj_Ref
     (Context : in out Exec_Context;
      Acc_Val : Word_Type)
     return Word_Ptr;
   --    If access value is zero or Null_Value
   --    then raise a null-deref exception.
   --    Otherwise, identify aliased object given region-index/proxy-index.
   --    Check that its "self" part matches, if not, raise a dangling-ref
   --    exception.
   --    If everything checks out, return a "ref" to the aliased object.

   function Get_Aliased_Obj_Ref
     (Context : in out Exec_Context;
      Acc_Val : Word_Type)
     return Word_Ptr is
   begin
      if Debug_Access_Types then
         Put_Line ("Get_Aliased_Obj_Ref, Acc_Val = " & Hex_Image (Acc_Val));
      end if;

      if Acc_Val = 0 or else Acc_Val = Null_Value then
         raise Constraint_Error;
      end if;

      declare
         Obj_Stg_Rgn : constant Stg_Rgn_Ptr :=
           Stg_Rgn_Table (Extract_Stg_Rgn_Index (Acc_Val));
         Obj_Proxy_Id : constant Proxy_Index := Extract_Proxy_Index (Acc_Val);
         Obj_Proxy_Ref : constant Word_Ptr :=
           Obj_Stg_Rgn.Proxy_Table.Proxies (Obj_Proxy_Id)'Access;
      begin
         --  Verify that all of the "check" digits match.
         pragma Assert
           (Fetch_Word (Obj_Proxy_Ref.all + Aliased_Obj_Self_Offset) =
              Acc_Val);
         return Obj_Proxy_Ref;
      end;
   end Get_Aliased_Obj_Ref;

   ------------------------

   procedure Allocate_From_Pool
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      --  func Allocate
      --    (Pool : in out Storage_Pool'Class;
      --     Val : Desig_Type)
      --    return Access_Type is ...

      --  Algorithm:
      --    Find/Create an aliased object in the same stg rgn as the Pool,
      --    initialize its self pointer to its index in the proxy table,
      --    initialize its payload to a copy of the Val object.
      --    TBD: Might want to be a "move" at some point, though only
      --         useful if it is frequently already in the correct stg rgn.
      --    Return an access value that identifies its region and its
      --    proxy index within region.  The "check" digits should already
      --    be set properly if the aliased/proxy object already exists.
      --    Otherwise, initialize them to the region, region-gen-#,
      --    (new) proxy index, and gen# = 1.

      Pool_Obj : constant Word_Type := Fetch_Word (Params, 1);
      --  NOTE: Not passed by ref because Pool param is polymorphic.

      Pool_Stg_Rgn : constant Stg_Rgn_Ptr :=
        Stg_Rgn_Of_Large_Obj (Pool_Obj);
      Val : constant Word_Type := Fetch_Word (Params, 2);
      Acc_Type_Desc : constant Non_Op_Map_Type_Ptr := Static_Link;
      Desig_Type : constant Non_Op_Map_Type_Ptr :=
                       Acc_Type_Desc.Parameters (1).Data.Type_Desc;
      Desig_Obj : constant Word_Type :=
        Get_New_Aliased_Obj (Context, Pool_Stg_Rgn, Desig_Type);
      Copy_Of_Val : constant Word_Type :=
         Copy_Object
           (Context    => Context,
            Type_Desc  => Desig_Type,
            Object     => Val,
            Stg_Rgn_Of => Pool_Obj);
      Result : constant Word_Type :=
        Fetch_Word (Desig_Obj + Aliased_Obj_Self_Offset);
   begin
      Store_Word (Desig_Obj + Aliased_Obj_Payload_Offset, Copy_Of_Val);
      Store_Word (Params, 0, Result);
      if Debug_Access_Types then
         Put_Line ("Allocate_From_Pool, Result = " & Hex_Image (Result));
         Put_Line ("Dump of aliased obj: ");
         Dump_Obj_With_Type (Desig_Obj, Desig_Type);
      end if;
   end Allocate_From_Pool;

   procedure Tick_Access
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
      --  func Tick_Access (Ali : in out Aliased_Obj) return Acc

      --  Algorithm:
      --    Check if aliased object "self" pointer already non-zero.
      --    if so, simply return that.  If is zero, then assign it
      --    an available proxy index, moving the prior aliased object
      --    with that index to the "usual" free list of available
      --    objects with two components (size = 3).
      --    If no "availble" proxy index, then assign a new one for
      --    the region of the aliased object.
      --  NOTE: We need to recognize aliased objects so when freeing them
      --        we do the "right" thing as far as bumping their proxy index
      --        and adding them to the aliased-obj free list, if their
      --        index is non-zero.  If zero, can just do the usual thing
      --        with the object.
      --        We could set a flag, as a side-effect of Tick_Access,
      --        inside the object's header, or change
      --        its type descriptor somehow, to make it recognizable.
      --        It may be that its module is already recognizable,
      --        meaning we don't really need to do anything.
      --        Conceivably a weird "size" could be used (e.g. 2 but non-poly).
      --  NOTE 2: Aliased obj *not* passed by ref, because not assignable.

      Aliased_Obj : constant Word_Type := Fetch_Word (Params, 1);
      Result : Word_Type;
   begin
      if Debug_Access_Types then
         Put_Line ("Tick_Access, Aliased_Obj = " & Hex_Image (Aliased_Obj));
         Dump_Obj_With_Type (Aliased_Obj, Large_Obj_Type_Desc (Aliased_Obj));
      end if;

      Result := Fetch_Word (Aliased_Obj + Aliased_Obj_Self_Offset);
      if Debug_Access_Types then
         Put_Line ("Tick_Access, Self_Access = " & Hex_Image (Result));
      end if;
      if Result = 0 or else Result = Null_Value then
         --  Not assigned a proxy index yet.
         --  Get an available proxy index in this region.
         declare
            Proxy_Stg_Rgn : constant Stg_Rgn_Ptr :=
              Stg_Rgn_Of_Large_Obj (Aliased_Obj);
         begin
            if Debug_Access_Types then
               Put_Line
                 ("Tick_Access, Calling Get_Available_Proxy_Id, region =" &
                  Proxy_Stg_Rgn.Index'Img);
            end if;
            Result := Get_Available_Proxy_Id (Context, Proxy_Stg_Rgn);
            if Debug_Access_Types then
               Put_Line
                 ("Tick_Access, New proxy self acc =" & Hex_Image (Result));
            end if;

            --  Save it in aliased obj
            Store_Word (Aliased_Obj + Aliased_Obj_Self_Offset, Result);
            --  Fill in slot in proxy table
            Proxy_Stg_Rgn.Proxy_Table.Proxies (Extract_Proxy_Index (Result)) :=
              Aliased_Obj;
         end;
      end if;
      --  Return proxy index (which is used as the access value).
      Store_Word (Params, 0, Result);
   end Tick_Access;

   procedure Deref_Var
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      --  func Deref (Acc)
      --    return aliased Aliased_Obj is ...

      --  Algorithm:
      --    If access value is zero or Null_Value
      --    then raise a null-deref exception.
      --    Otherwise, identify aliased object given region-index/proxy-index.
      --    Check that its "self" part matches, if not, raise a dangling-ref
      --    exception.
      --    If everything checks out, return a "ref" to the aliased object.
      Acc_Val : constant Word_Type := Fetch_Word (Params, 1);
      pragma Assert (Acc_Val /= 0 and then Acc_Val /= Null_Value);
      Result : constant Word_Ptr := Get_Aliased_Obj_Ref (Context, Acc_Val);
   begin
      Store_Word (Params, 0, Result.all);  --  *Not* returned by reference
   end Deref_Var;

   procedure Deref_Const
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      --  func Deref_Const (Acc)
      --    return aliased constant Aliased_Obj is ...
      --  Algorithm:
      --    Basically same as Deref_Var, except we return a constant
      --    ref rather than a "var" ref to the aliased obj.
   begin
      --  Identical algorithm!
      Deref_Var (Context, Params, Static_Link);
   end Deref_Const;

   -------------------

   type Large_Atomic_Obj is record
      Header : Word_Type;
      Value : Word_Type;
      pragma Atomic (Value);
   end record;

   type Large_Atom_Ptr is access all Large_Atomic_Obj;
   for Large_Atom_Ptr'Storage_Size use 0;
   pragma No_Strict_Aliasing (Large_Atom_Ptr);

   function To_Atom_Ptr is new Ada.Unchecked_Conversion
     (Word_Type, Large_Atom_Ptr);

   use type C.size_t;
   type uint64 is mod 2**64;
   for uint64'Size use 64;

   --  Memory models from C11

   Relaxed : constant := 0;
   Consume : constant := 1;
   Acquire : constant := 2;
   Release : constant := 3;
   Acq_Rel : constant := 4;
   Seq_Cst : constant := 5;
   Last    : constant := 6;

   subtype Mem_Model is Integer range Relaxed .. Last;

   function C_Atomic_Exchange_8
     (M_Ptr : System.Address;
      Val : Word_Type;
      S_Model : Mem_Model) return Word_Type;
   pragma Import (C, C_Atomic_Exchange_8, "__atomic_exchange_8");
   --  "8-byte" version of atomic exchange.

   pragma Assert (Word_Type'Size = 8 * 8);

   function Builtin_Atomic_Exchange
     (Item_Address : System.Address; Value : Word_Type) return Word_Type;

   function Builtin_Atomic_Exchange
     (Item_Address : System.Address; Value : Word_Type) return Word_Type is
   begin
      return C_Atomic_Exchange_8
        (M_Ptr => Item_Address,
         Val => Value,
         S_Model => Seq_Cst);
   end Builtin_Atomic_Exchange;

   function C_Atomic_Compare_Exchange_8
     (M_Ptr, E_Ptr : System.Address; Desired : Word_Type;
      S_Model : Mem_Model; F_Model : Mem_Model) return C.unsigned_char;
   pragma Import
     (C, C_Atomic_Compare_Exchange_8, "__atomic_compare_exchange_8");
   --  "8-byte" version of atomic compare exchange

   function Builtin_Atomic_Compare_Exchange
       (Item_Address : System.Address;
        Prior_Address : System.Address;
        Desired : Word_Type) return Boolean;

   function Builtin_Atomic_Compare_Exchange
       (Item_Address : System.Address;
        Prior_Address : System.Address;
        Desired : Word_Type) return Boolean
   is
      Result : C.unsigned_char;
      use type C.unsigned_char;
   begin
      Result := C_Atomic_Compare_Exchange_8
        (M_Ptr => Item_Address,
         E_Ptr => Prior_Address,
         Desired => Desired,
         S_Model => Seq_Cst,
         F_Model => Seq_Cst);
      return C.unsigned_char'Pos (Result) /= 0;
   end Builtin_Atomic_Compare_Exchange;

   procedure Atomic_Set_Value
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      --  procedure Set_Value(A : aliased in out Atomic; Val : Content_Type)
      --   with Import, External_Name => #atomic_set_value;
      --  --  Atomically set the new value
      Atom_Addr : constant Word_Ptr := Fetch_Word_Ptr (Params, 0);
      pragma Assert (Large_Obj_Size (Atom_Addr.all) = 2);

      Val : constant Word_Type := Fetch_Word (Params, 1);
   begin
      To_Atom_Ptr (Atom_Addr.all).Value := Val;
   end Atomic_Set_Value;

   procedure Atomic_Value
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      --  function Value(A : aliased Atomic) return Content_Type
      --    with Import, External_Name => #atomic_value;
      --  -- Return the current value
      Atom_Addr : constant Word_Ptr := Fetch_Word_Ptr (Params, 1);
      pragma Assert (Large_Obj_Size (Atom_Addr.all) = 2);
   begin
      Store_Word (Params, 0, To_Atom_Ptr (Atom_Addr.all).Value);
   end Atomic_Value;

   procedure Atomic_Exchange
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      --  function Exchange(A : aliased in out Atomic;
      --    New_Val : Content_Type) return Content_Type
      --    with Import, External_Name => #atomic_exchange;
      --  --  Result := Value(A); Set_Value(A, New_Val)
      Atom_Addr : constant Word_Ptr := Fetch_Word_Ptr (Params, 1);
      pragma Assert (Large_Obj_Size (Atom_Addr.all) = 2);

      New_Val : constant Word_Type := Fetch_Word (Params, 2);
      Result : Word_Type;
   begin
      Result := Builtin_Atomic_Exchange
                  (Item_Address => To_Atom_Ptr (Atom_Addr.all).Value'Address,
                   Value => New_Val);
      Store_Word (Params, 0, Result);
   end Atomic_Exchange;

   procedure Atomic_Compare_And_Exchange
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      --  function Compare_And_Exchange(A : aliased in out Atomic;
      --    Expected_Val, New_Val : Content_Type) return Content_Type
      --    with Import, External_Name => #atomic_compare_and_exchange;
      --  --  If Value(A) = Expected_Val, then set Value(A) to New_Val.
      --  --  In any case, return the prior value.
      Atom_Addr : constant Word_Ptr := Fetch_Word_Ptr (Params, 1);
      pragma Assert (Large_Obj_Size (Atom_Addr.all) = 2);

      Expected_Val : Word_Type := Fetch_Word (Params, 2);
      pragma Atomic (Expected_Val);

      New_Val : constant Word_Type := Fetch_Word (Params, 3);

      Was_Exchanged : constant Boolean :=
        Builtin_Atomic_Compare_Exchange
         (Item_Address => To_Atom_Ptr (Atom_Addr.all).Value'Address,
          Prior_Address => Expected_Val'Address,
          Desired => New_Val);
      pragma Unreferenced (Was_Exchanged);
   begin
      Store_Word (Params, 0, Expected_Val);
   end Atomic_Compare_And_Exchange;

   procedure Atomic_Fetch_And_Add
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      --  function Fetch_And_Add(A : aliased in out Atomic;
      --    Value : Content_Type) return Content_Type
      --    with Import, External_Name => #atomic_fetch_and_add;
      --  -- Result := Value (A); Set_Value(A) = Result + Value
      Atom_Addr : constant Word_Ptr := Fetch_Word_Ptr (Params, 1);
      pragma Assert (Large_Obj_Size (Atom_Addr.all) = 2);

      Value_To_Add : constant Word_Type := Fetch_Word (Params, 2);

      Old_Value : aliased Word_Type := To_Atom_Ptr (Atom_Addr.all).Value;
      pragma Atomic (Old_Value);

      New_Value : Word_Type := Old_Value + Value_To_Add;
   begin
      --  Keep iterating until the exchange succeeds
      while not Builtin_Atomic_Compare_Exchange
                  (Item_Address => To_Atom_Ptr (Atom_Addr.all).Value'Address,
                   Prior_Address => Old_Value'Address,
                   Desired => New_Value)
      loop
         New_Value := Old_Value + Value_To_Add;
      end loop;

      --  OK, we successfully set the value, atomically, to
      --  Old_Value + Value_To_Add
      Store_Word (Params, 0, Old_Value);
   end Atomic_Fetch_And_Add;

   procedure Atomic_Object_Exchange
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      --  function Atomic_Exchange
      --    (Item : aliased in out Atomic_Type; Value : Atomic_Type)
      --    return Atomic_Type
      --    with Import, External_Name => "#atomic_object_exchange";
      --  --  Assign Value to Item, and return the previous value of Item,
      --  --  which is an object of an elementary type in strict Ada
      Item : constant Word_Ptr := Fetch_Word_Ptr (Params, 1);
      New_Val : constant Word_Type := Fetch_Word (Params, 2);
   begin
      Store_Word
        (Params, 0,
         Builtin_Atomic_Exchange
           (Item_Address => Item.all'Address, Value => New_Val));
   end Atomic_Object_Exchange;

   procedure Atomic_Object_Compare_And_Exchange
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      --  function Atomic_Compare_And_Exchange
      --    (Item, Prior : aliased in out Atomic_Type;
      --     Desired : Atomic_Type) return Boolean
      --    with Import,
      --      External_Name => "#atomic_object_compare_and_exchange";
      --  --  If Item = Prior, then assign Desired to Item and return True,
      --  --  else assign Item to Prior and return False
      Item : constant Word_Ptr := Fetch_Word_Ptr (Params, 1);
      Prior : constant Word_Ptr := Fetch_Word_Ptr (Params, 2);
      Desired : constant Word_Type := Fetch_Word (Params, 3);
   begin
      Store_Word
        (Params, 0,
         Boolean'Pos
           (Builtin_Atomic_Compare_Exchange
              (Item_Address => Item.all'Address,
               Prior_Address => Prior.all'Address,
               Desired => Desired)));
   end Atomic_Object_Compare_And_Exchange;

   use Type_Descriptor_Ops;

   function Component (Obj : Word_Type; Index : Positive)
     return Word_Type is
     (Content_Of_Virtual_Address
        (Obj + Large_Obj_Header_Size + Offset_Within_Area (Index - 1)));

   function Tagged_Parent (Desc : Non_Op_Map_Type_Ptr)
     return Non_Op_Map_Type_Ptr is
   --  Return the parent of a specific tagged type, or null
     (if Desc.Is_Tagged and then not Desc.Is_Polymorphic
        and then Desc.Parent_Type /= null and then Desc.Parent_Type.Is_Tagged
      then Desc.Parent_Type else null);

   function Is_View_Of
     (Type_Desc, Actual : Non_Op_Map_Type_Ptr) return Boolean is
   --  Return True if Type_Desc is a proper ancestor of tagged type Actual
     (Type_Desc.Is_Tagged and then Tagged_Parent (Actual) /= null
        and then
          (Tagged_Parent (Actual) = Type_Desc
           or else Is_View_Of (Type_Desc, Tagged_Parent (Actual))));

   function Compare_Records
     (Context : in out Exec_Context; Left, Right : Word_Type;
      Type_Desc : Non_Op_Map_Type_Ptr;
      Use_Equality_Op : Boolean := True) return Ordering;
   --  Compare two records, looking only at the components of Type_Desc, which
   --  is their type or an ancestor of it.  An "=" that the user declared for
   --  a record type is used for components of that type (RM 4.5.2(14)), and
   --  for the type itself if Use_Equality_Op is True.

   function Compare_Values
     (Context : in out Exec_Context; Left, Right : Word_Type;
      Type_Desc : Non_Op_Map_Type_Ptr;
      Is_Component : Boolean := True)
      return Ordering is
   --  Compare two values of the type described by Type_Desc.  Is_Component is
   --  False if they are the operands of the predefined "=".
   --  Return Unordered if they are different but have no order, which is
   --  the case for records and for anything that is null.
      Left_Type, Right_Type : Non_Op_Map_Type_Ptr;

      function Is_Array_Type (Desc : Non_Op_Map_Type_Ptr) return Boolean is
      --  Return True if Desc is for an Array_Types.Array_Type, which is a
      --  record with bounds and data
         Name : constant String := Strings.To_String (Desc.Name);
      begin
         return Desc.Num_Components = 2
           and then Skip_Over_Op_Map (Desc.Components (2).Type_Desc)
             .Type_Kind = Basic_Array_Kind
           and then Ada.Strings.Fixed.Index (Name, "Array_Types") > 0;
      end Is_Array_Type;
   begin
      if Left = Right then
         return Equal;
      elsif Is_Small (Type_Desc) then
         if Is_Null_Value (Left, Type_Desc)
           or else Is_Null_Value (Right, Type_Desc)
         then
            return Unordered;
         else
            return (if Left < Right then Less else Greater);
         end if;
      elsif Is_Large_Null (Left) or else Is_Large_Null (Right) then
         return
           (if Is_Large_Null (Left) and then Is_Large_Null (Right)
            then Equal else Unordered);
      elsif Is_Special_Large_Value (Left)
        or else Is_Special_Large_Value (Right)
      then
         --  A Univ_String
         return Univ_Strings.Compare
           (Univ_Strings.From_Word_Type (Left),
            Univ_Strings.From_Word_Type (Right));
      end if;

      Left_Type := Large_Obj_Type_Desc (Left);
      Right_Type := Large_Obj_Type_Desc (Right);

      if Is_View_Of (Type_Desc, Left_Type)
        and then Is_View_Of (Type_Desc, Right_Type)
      then
         --  A comparison of two view conversions
         return Compare_Records (Context, Left, Right, Type_Desc);
      elsif Left_Type.Type_Kind = Basic_Array_Kind then
         --  The first word is the length.  Compare as RM 4.5.2 says for
         --  one-dimensional arrays with discrete components.
         declare
            Left_Len : constant Word_Type := Component (Left, 1);
            Right_Len : constant Word_Type := Component (Right, 1);
            Comp_Type : constant Non_Op_Map_Type_Ptr :=
              Basic_Array_Comp_Type (Left_Type);
         begin
            for I in 1 .. Integer (Word_Type'Min (Left_Len, Right_Len)) loop
               declare
                  Result : constant Ordering := Compare_Values
                    (Context, Component (Left, I + 1),
                     Component (Right, I + 1), Comp_Type);
               begin
                  if Result /= Equal then
                     return Result;
                  end if;
               end;
            end loop;
            return
              (if Left_Len = Right_Len then Equal
               elsif Left_Len < Right_Len then Less else Greater);
         end;
      elsif Left_Type /= Right_Type
        and then
          (Left_Type.Is_Tagged or else Right_Type.Is_Tagged
           or else Left_Type.Num_Components /= Right_Type.Num_Components)
      then
         --  The operands of an untagged type can have different descriptors
         --  after a conversion between a type and one derived from it
         return Unordered;
      elsif Is_Array_Type (Left_Type) then
         --  The bounds do not matter
         return Compare_Values
           (Context, Component (Left, 2), Component (Right, 2),
            Skip_Over_Op_Map (Left_Type.Components (2).Type_Desc));
      else
         return Compare_Records
           (Context, Left, Right, Left_Type,
            Use_Equality_Op => Is_Component or else Left_Type.Is_Tagged);
      end if;
   end Compare_Values;

   function Compare_Records
     (Context : in out Exec_Context; Left, Right : Word_Type;
      Type_Desc : Non_Op_Map_Type_Ptr;
      Use_Equality_Op : Boolean := True) return Ordering
   is
      function To_Desc is new Ada.Unchecked_Conversion
        (Non_Op_Map_Type_Ptr, Type_Descriptor_Ptr);

      Parent : constant Non_Op_Map_Type_Ptr := Tagged_Parent (Type_Desc);

      First : Positive := 1;
   begin
      if Type_Desc.Equality_Op /= 0 and then Use_Equality_Op then
         declare
            Params : array (0 .. 2) of aliased Word_Type := (0, Left, Right);
         begin
            Execute_Compiled_Nth_Op_Of_Type
              (Context,
               Params      => Params (0)'Unchecked_Access,
               Static_Link => To_Desc (Type_Desc),
               Target_Base => Type_Area,
               Op_Index    => Type_Desc.Equality_Op);
            return (if Params (0) = 0 then Unordered else Equal);
         end;
      elsif Parent /= null then
         if Compare_Records (Context, Left, Right, Parent) /= Equal then
            return Unordered;
         end if;
         First := Parent.Num_Components + 1;
      end if;

      for I in First .. Type_Desc.Num_Components loop
         if Compare_Values
           (Context, Component (Left, I), Component (Right, I),
            Skip_Over_Op_Map (Type_Desc.Components (I).Type_Desc)) /= Equal
         then
            return Unordered;
         end if;
      end loop;
      return Equal;
   end Compare_Records;

   procedure Structural_Compare
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
      --  func "=?" (Left, Right : T) return Ordering
      --  The predefined comparison of a composite type.  Static_Link is the
      --  type of the operands, or an ancestor of it if they are view
      --  conversions.
   begin
      Store_Word (Params, 0, Ordering'Pos (Compare_Values
        (Context, Fetch_Word (Params, 1), Fetch_Word (Params, 2), Static_Link,
         Is_Component => False)));
   end Structural_Compare;

   procedure Class_Compare
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
      --  "class_compare"(T'Class, T'Class) -> Ordering, for a tagged type T
   pragma Export (Ada, Class_Compare, "_psc_class_compare");

   procedure Class_Compare
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Left   : constant Word_Type := Fetch_Word (Params, 1);
      Right  : constant Word_Type := Fetch_Word (Params, 2);
      Result : Ordering := Unordered;
   begin
      if Is_Large_Null (Left) or else Is_Large_Null (Right) then
         Result :=
           (if Is_Large_Null (Left) and then Is_Large_Null (Right)
            then Equal else Unordered);
      else
         --  The header of the value identifies its actual type, even within
         --  a polymorphic object.
         Result := Compare_Values
           (Context, Left, Right, Large_Obj_Type_Desc (Left));
      end if;
      Store_Word (Params, 0, Ordering'Pos (Result));
   end Class_Compare;

   ----------
   -- Tags --
   ----------

   function Specific (Desc : Non_Op_Map_Type_Ptr) return Non_Op_Map_Type_Ptr is
     (if Desc.Is_Polymorphic then Skip_Over_Op_Map (Desc.Root_Type_Desc)
      else Desc);

   function Tagged_Type (Index : Word_Type) return Non_Op_Map_Type_Ptr is
   --  Return the type descriptor with the given index, or null
     (if Index not in 1 .. Word_Type (Num_Type_Descriptors) then null
      else To_Type_Desc (Type_Index (Index)));

   procedure Tag_Of_Type
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Index_Of_Type() -> Integer
   pragma Export (Ada, Tag_Of_Type, "_psc_tag_of_type");

   procedure Tag_Of_Type
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
   begin
      Store_Word
        (Params, 0, Word_Type (Specific (Skip_Over_Op_Map
           (Get_Formal_Type_Or_Op_Map (Static_Link, 1))).Index));
   end Tag_Of_Type;

   procedure Tag_Of_Object
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Index_Of_Object(Its_Type+) -> Integer
   pragma Export (Ada, Tag_Of_Object, "_psc_tag_of_object");

   procedure Tag_Of_Object
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
      Obj  : constant Word_Type := Fetch_Word (Params, 1);
      Desc : Non_Op_Map_Type_Ptr;
   begin
      if Is_Large_Null (Obj) then
         Store_Word (Params, 0, 0);
      else
         Desc := Skip_Over_Op_Map (Large_Obj_Type_Desc (Obj));
         if Desc.Is_Polymorphic then
            --  Use the type of the value.  The root type is the interface if
            --  the object is seen as one with a different operation map.
            Desc := Skip_Over_Op_Map (Desc.Components (1).Type_Desc);
         end if;
         Store_Word (Params, 0, Word_Type (Desc.Index));
      end if;
   end Tag_Of_Object;

   procedure Tag_Name
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Name(Index : Integer) -> Univ_String
   pragma Export (Ada, Tag_Name, "_psc_tag_name");

   procedure Tag_Name
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
      Desc : constant Non_Op_Map_Type_Ptr :=
        Tagged_Type (Fetch_Word (Params, 1));
   begin
      Store_Word (Params, 0,
        Univ_Strings.To_Word_Type
          ((if Desc = null
            then Univ_Strings.From_String ("", Fetch_Word (Params, 0))
            else Univ_Strings.From_U_String
              (Desc.Name, Fetch_Word (Params, 0)))));
   end Tag_Name;

   procedure Tag_Parent
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Parent(Index : Integer) -> Integer
   pragma Export (Ada, Tag_Parent, "_psc_tag_parent");

   procedure Tag_Parent
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
      Desc : constant Non_Op_Map_Type_Ptr :=
        Tagged_Type (Fetch_Word (Params, 1));
   begin
      Store_Word
        (Params, 0,
         (if Desc = null or else Tagged_Parent (Desc) = null then 0
          else Word_Type (Tagged_Parent (Desc).Index)));
   end Tag_Parent;

   procedure Tag_Interface
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Nth_Interface(Index, N : Integer) -> Integer
   pragma Export (Ada, Tag_Interface, "_psc_tag_interface");

   procedure Tag_Interface
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
      Desc : constant Non_Op_Map_Type_Ptr :=
        Tagged_Type (Fetch_Word (Params, 1));
      N : constant Word_Type := Fetch_Word (Params, 2);
   begin
      Store_Word
        (Params, 0,
         (if Desc = null or else Desc.Interface_Views = null
            or else N not in 1 .. Desc.Interface_Views'Length
          then 0
          else Word_Type (Specific (Skip_Over_Op_Map
            (Desc.Interface_Views (Positive (N)).Interface_Desc)).Index)));
   end Tag_Interface;

   procedure Tag_Is_Abstract
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Is_Abstract(Index : Integer) -> Boolean
   pragma Export (Ada, Tag_Is_Abstract, "_psc_tag_is_abstract");

   procedure Tag_Is_Abstract
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
      Desc : constant Non_Op_Map_Type_Ptr :=
        Tagged_Type (Fetch_Word (Params, 1));
   begin
      Store_Word (Params, 0, Boolean'Pos
        (Desc /= null
         and then (Desc.Is_Abstract or else Desc.Is_Partially_Abstract)));
   end Tag_Is_Abstract;

   procedure Tag_Num_Types
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Num_Types() -> Integer
   pragma Export (Ada, Tag_Num_Types, "_psc_tag_num_types");

   procedure Tag_Num_Types
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
   begin
      Store_Word (Params, 0, Word_Type (Num_Type_Descriptors));
   end Tag_Num_Types;

   procedure Tag_Is_Tag
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Is_Tag(Index : Integer) -> Boolean
   pragma Export (Ada, Tag_Is_Tag, "_psc_tag_is_tag");

   procedure Tag_Is_Tag
     (Context : in out Exec_Context;
      Params : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
      Index : constant Word_Type := Fetch_Word (Params, 1);
      Desc : constant Non_Op_Map_Type_Ptr := Tagged_Type (Index);
   begin
      Store_Word (Params, 0, Boolean'Pos
        (Desc /= null and then Desc.Is_Tagged
         and then not Desc.Is_Polymorphic
         and then Word_Type (Desc.Index) = Index));
   end Tag_Is_Tag;

   use Strings;
   procedure Adjusted_Copy
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func "copy" (Value : optional T) -> optional T
   --  Return a copy of Value for which Adjust has been called
   pragma Export (Ada, Adjusted_Copy, "_psc_adjusted_copy");

   procedure Adjusted_Copy
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
   begin
      Store_Word
        (Params, 0, Copy_Object
           (Context, Get_Formal_Type_Or_Op_Map (Static_Link, 1),
            Fetch_Word (Params, 1), Fetch_Word (Params, 0)));
      Finalization.Perform
        (Context, Adjust_Object, Params);
   end Adjusted_Copy;

   -------- Loops with a procedural iterator --------

   protected Loop_Tokens is
      procedure Next (Token : out Word_Type);
   private
      Last : Word_Type := 0;
   end Loop_Tokens;

   protected body Loop_Tokens is
      procedure Next (Token : out Word_Type) is
      begin
         Last := Word_Type'Succ (Last);
         Token := Last;
      end Next;
   end Loop_Tokens;

   procedure New_Loop_Token
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func New_Token() -> Integer
   pragma Export (Ada, New_Loop_Token, "_psc_new_loop_token");

   procedure New_Loop_Token
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Token : Word_Type;
   begin
      Loop_Tokens.Next (Token);
      Store_Word (Params, 0, Token);
   end New_Loop_Token;

   procedure Execute_Loop
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Execute(Token : Integer; Loop_Call : func())
   --  Call Loop_Call, and return also after Leave (Token)
   pragma Export (Ada, Execute_Loop, "_psc_execute_loop");

   procedure Execute_Loop
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Token   : constant Word_Type := Fetch_Word (Params, 0);
      Args    : aliased Word_Type := 0;
      Shifted : Exec_Context := Context;
   begin
      --  Leave the parameters of the built-in alone
      Shifted.Start_Callee_Locals := 100;
      Call_Through_Operation_Desc_Exported
        (Shifted, Fetch_Word (Params, 1), Args'Unchecked_Access);
   exception
      when Raised_In_Program =>
         if Current_Exception (Context.Server_Index) /= -Token
           or else Is_Aborting (Context.Server_Index)
         then
            raise;
         end if;
         Set_Current_Exception (Context.Server_Index, Null_Virtual_Address);
   end Execute_Loop;

   procedure Leave_Loop
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Leave(Token : Integer)
   pragma Export (Ada, Leave_Loop, "_psc_leave_loop");

   procedure Leave_Loop
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
   begin
      Raise_Leave_Loop (Context, Fetch_Word (Params, 0));
   end Leave_Loop;

   procedure Finalize_Component
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  proc "finalize_component" (var Comp : optional Component_Type)
   --  Finalize the controlled parts of a component before it is replaced
   pragma Export (Ada, Finalize_Component, "_psc_finalize_component");

   procedure Finalize_Component
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Comp_Type : constant Type_Descriptor_Ptr :=
        Get_Formal_Type_Or_Op_Map (Static_Link, 1);
   begin
      if not Is_Small (Comp_Type) then
         Finalization.Finalize_Object
           (Context, Virtual_To_Physical_Address (Fetch_Word (Params, 0)));
      end if;
   end Finalize_Component;

   procedure Fill_Array
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  proc "fill_array" (var Arr : Array_Type; Fill : proc())
   --  Call Fill, which sets the components of Arr, all null at the start.  If
   --  it raises an exception, finalize the components that are done.
   pragma Export (Ada, Fill_Array, "_psc_fill_array");

   procedure Fill_Array
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Arr     : constant Word_Type := Fetch_Word (Params, 0);
      Args    : aliased Word_Type := 0;
      Shifted : Exec_Context := Context;
   begin
      --  Leave the parameters of the built-in alone
      Shifted.Start_Callee_Locals := 100;
      Call_Through_Operation_Desc_Exported
        (Shifted, Fetch_Word (Params, 1), Args'Unchecked_Access);
   exception
      when others =>
         Finalization.Clean_Up
           (Shifted, Virtual_To_Physical_Address (Arr));
         raise;
   end Fill_Array;

begin

   Register_Builtin (String_Lookup ("#tag_of_type"), Tag_Of_Type'Access);
   Register_Builtin (String_Lookup ("#tag_of_object"), Tag_Of_Object'Access);
   Register_Builtin (String_Lookup ("#tag_name"), Tag_Name'Access);
   Register_Builtin (String_Lookup ("#tag_parent"), Tag_Parent'Access);
   Register_Builtin (String_Lookup ("#tag_interface"), Tag_Interface'Access);
   Register_Builtin
     (String_Lookup ("#tag_is_abstract"), Tag_Is_Abstract'Access);
   Register_Builtin (String_Lookup ("#tag_num_types"), Tag_Num_Types'Access);
   Register_Builtin (String_Lookup ("#tag_is_tag"), Tag_Is_Tag'Access);

   Register_Builtin
     (String_Lookup ("#class_compare"), Class_Compare'Access);

   Register_Builtin
     (String_Lookup ("#structural_compare"), Structural_Compare'Access);

   Builtins.Register_Builtin
     (String_Lookup ("#ada202x_bool_from_univ"),
      Bool_From_Univ'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#ada202x_bool_to_univ"), Bool_To_Univ'Access);

   Register_Builtin
     (Strings.String_Lookup ("#raise_exception_occurrence"),
        Raise_Exception_Occurrence'Access);
   Register_Builtin
     (Strings.String_Lookup ("#exception_name"),
        Exception_Name'Access);
   Register_Builtin
     (String_Lookup ("#check_range"), Check_Range'Access);
   Register_Builtin
     (String_Lookup ("#check_modular_range"), Check_Modular_Range'Access);
   Register_Builtin
     (String_Lookup ("#check_real_range"), Check_Real_Range'Access);
   Register_Builtin
     (String_Lookup ("#check_last"), Check_Last'Access);
   Register_Builtin
     (String_Lookup ("#check_modular_last"), Check_Modular_Last'Access);
   Register_Builtin
     (String_Lookup ("#check_real_last"), Check_Real_Last'Access);
   Register_Builtin
     (String_Lookup ("#range_length"), Range_Length'Access);
   Register_Builtin
     (String_Lookup ("#modular_range_length"), Modular_Range_Length'Access);
   Register_Builtin
     (String_Lookup ("#univ_bit_and"), Univ_Bit_And'Access);
   Register_Builtin
     (String_Lookup ("#univ_bit_or"), Univ_Bit_Or'Access);
   Register_Builtin
     (String_Lookup ("#univ_bit_xor"), Univ_Bit_Xor'Access);
   Register_Builtin
     (String_Lookup ("#boolean_combine"), Boolean_Combine'Access);
   Register_Builtin
     (String_Lookup ("#strict_ada_check_failed"),
      Strict_Ada_Check_Failed'Access);
   Register_Builtin
     (String_Lookup ("#strict_ada_growth_check"),
      Strict_Ada_Growth_Check'Access);

   Register_Builtin
     (String_Lookup ("#allocate_from_pool"), Allocate_From_Pool'Access);
   Register_Builtin
     (String_Lookup ("#tick_access"), Tick_Access'Access);
   Register_Builtin
     (String_Lookup ("#deref_var"), Deref_Var'Access);
   Register_Builtin
     (String_Lookup ("#deref_const"), Deref_Const'Access);

   Register_Builtin
     (Strings.String_Lookup ("#atomic_set_value"),
        Atomic_Set_Value'Access);
   Register_Builtin
     (Strings.String_Lookup ("#atomic_value"),
        Atomic_Value'Access);
   Register_Builtin
     (Strings.String_Lookup ("#atomic_exchange"),
        Atomic_Exchange'Access);
   Register_Builtin
     (Strings.String_Lookup ("#atomic_compare_and_exchange"),
        Atomic_Compare_And_Exchange'Access);
   Register_Builtin
     (Strings.String_Lookup ("#atomic_fetch_and_add"),
        Atomic_Fetch_And_Add'Access);
   Register_Builtin
     (Strings.String_Lookup ("#atomic_object_exchange"),
        Atomic_Object_Exchange'Access);
   Register_Builtin
     (Strings.String_Lookup ("#atomic_object_compare_and_exchange"),
        Atomic_Object_Compare_And_Exchange'Access);

   Register_Builtin
     (String_Lookup ("#adjusted_copy"), Adjusted_Copy'Access);
   Register_Builtin
     (String_Lookup ("#new_loop_token"), New_Loop_Token'Access);
   Register_Builtin
     (String_Lookup ("#execute_loop"), Execute_Loop'Access);
   Register_Builtin
     (String_Lookup ("#leave_loop"), Leave_Loop'Access);
   Register_Builtin
     (String_Lookup ("#finalize_component"), Finalize_Component'Access);
   Register_Builtin (String_Lookup ("#fill_array"), Fill_Array'Access);

end PSC.Interpreter.Ada202x_Builtins;
