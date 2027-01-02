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

with Ada.Containers.Vectors;
with Ada.Streams.Stream_IO;
with Ada.Strings.Fixed;
with Ada.Unchecked_Conversion;
with GNAT.Task_Lock;
with Interfaces;
with System.Storage_Elements;

with PSC.Interpreter.Builtins;
with PSC.Interpreter.Heap;
with PSC.Interpreter.Host_IO;            use PSC.Interpreter.Host_IO;
with PSC.Strings;
pragma Elaborate (PSC.Interpreter.Builtins);
pragma Elaborate (PSC.Strings);

package body PSC.Interpreter.Streams is

   use Type_Descriptor_Ops;

   function To_Type_Desc is new Ada.Unchecked_Conversion
     (Non_Op_Map_Type_Ptr, Type_Descriptor_Ptr);

   function To_Address (Ptr : Word_Ptr) return Word_Type is
     (Word_Type (System.Storage_Elements.To_Integer (Ptr.all'Address)));

   type Param_Array is array (Natural range <>) of aliased Word_Type;

   -------------
   -- Buffers --
   -------------

   --  The bytes that go to or come from a stream.  The operations of
   --  Root_Stream_Type get the address of a buffer, and use Get_Byte and
   --  Put_Byte.

   Max_Buffer : constant := 4096;
   subtype Byte is Interfaces.Unsigned_8;
   use type Byte;
   type Byte_Array is array (1 .. Max_Buffer) of Byte;

   type Buffer is limited record
      Bytes : Byte_Array;
      Last  : Natural := 0;
   end record;
   type Buffer_Ptr is access all Buffer;
   pragma No_Strict_Aliasing (Buffer_Ptr);

   function To_Buffer (Address : Word_Type) return Buffer_Ptr;
   function Address_Of (Buf : Buffer) return Word_Type is
     (Word_Type (System.Storage_Elements.To_Integer (Buf'Address)));

   function To_Buffer (Address : Word_Type) return Buffer_Ptr is
      function Convert is new Ada.Unchecked_Conversion
        (System.Address, Buffer_Ptr);
   begin
      return Convert (System.Storage_Elements.To_Address
        (System.Storage_Elements.Integer_Address (Address)));
   end To_Buffer;

   type Stream_Info is record
      Access_Value : Word_Type;
      --  The first parameter of the attribute
      Object       : Word_Ptr;
      --  Address of the word that denotes the stream object
      Type_Desc    : Non_Op_Map_Type_Ptr;
   end record;

   function Make_Stream (Access_Value : Word_Type) return Stream_Info;
   --  Raise Constraint_Error if Access_Value is null

   function Make_Stream (Access_Value : Word_Type) return Stream_Info is
      Obj : constant Word_Ptr := Heap.Specific_Object (Access_Value);
   begin
      return
        (Access_Value, Obj, Skip_Over_Op_Map (Large_Obj_Type_Desc (Obj.all)));
   end Make_Stream;

   procedure Call_Stream
     (Context : in out Exec_Context; Stream : Stream_Info;
      Op : Root_Stream_Op; Params : Word_Ptr);
   --  Call the operation of the stream

   procedure Call_Stream
     (Context : in out Exec_Context; Stream : Stream_Info;
      Op : Root_Stream_Op; Params : Word_Ptr) is
   begin
      if Stream.Type_Desc.Root_Stream_Ops (Op) = 0 then
         raise Program_Error with "not a stream";
      end if;
      Execute_Compiled_Nth_Op_Of_Type
        (Context,
         Params      => Params,
         Static_Link => To_Type_Desc (Stream.Type_Desc),
         Target_Base => Type_Area,
         Op_Index    => Stream.Type_Desc.Root_Stream_Ops (Op));
   end Call_Stream;

   procedure Flush
     (Context : in out Exec_Context; Stream : Stream_Info;
      Buf : in out Buffer);
   --  Write the bytes in the buffer to the stream

   procedure Flush
     (Context : in out Exec_Context; Stream : Stream_Info;
      Buf : in out Buffer)
   is
      Params : Param_Array :=
        (To_Address (Stream.Object), Address_Of (Buf), Word_Type (Buf.Last));
   begin
      if Buf.Last > 0 then
         Buf.Last := 0;
         Call_Stream (Context, Stream, Put_Bytes_Op, Params (0)'Unchecked_Access);
      end if;
   end Flush;

   procedure Put_Word
     (Context : in out Exec_Context; Stream : Stream_Info;
      Buf : in out Buffer; Value : Word_Type; Num_Bytes : Natural);
   --  Write the low bytes of Value, the lowest one first

   procedure Put_Word
     (Context : in out Exec_Context; Stream : Stream_Info;
      Buf : in out Buffer; Value : Word_Type; Num_Bytes : Natural)
   is
      Rest : Unsigned_Word_Type := To_Unsigned_Word (Value);
   begin
      if Buf.Last + Num_Bytes > Max_Buffer then
         Flush (Context, Stream, Buf);
      end if;
      for I in 1 .. Num_Bytes loop
         Buf.Last := Buf.Last + 1;
         Buf.Bytes (Buf.Last) := Byte (Rest mod 256);
         Rest := Rest / 256;
      end loop;
   end Put_Word;

   procedure Fill
     (Context : in out Exec_Context; Stream : Stream_Info;
      Buf : in out Buffer; Num_Bytes : Positive);
   --  Read this number of bytes from the stream.  Ada.IO_Exceptions.End_Error
   --  is propagated from there if there are fewer.

   procedure Fill
     (Context : in out Exec_Context; Stream : Stream_Info;
      Buf : in out Buffer; Num_Bytes : Positive)
   is
      Params : Param_Array :=
        (To_Address (Stream.Object), Address_Of (Buf), Word_Type (Num_Bytes));
   begin
      Call_Stream (Context, Stream, Get_Bytes_Op, Params (0)'Unchecked_Access);
      Buf.Last := Num_Bytes;
   end Fill;

   function Word_At
     (Buf : Buffer; First : Positive; Num_Bytes : Positive;
      Is_Signed : Boolean) return Word_Type;
   --  The inverse of Put_Word

   function Word_At
     (Buf : Buffer; First : Positive; Num_Bytes : Positive;
      Is_Signed : Boolean) return Word_Type
   is
      Result : Unsigned_Word_Type :=
        (if Is_Signed and then Buf.Bytes (First + Num_Bytes - 1) >= 128
         then Unsigned_Word_Type'Last else 0);
   begin
      for I in reverse 0 .. Num_Bytes - 1 loop
         Result := Result * 256 + Unsigned_Word_Type (Buf.Bytes (First + I));
      end loop;
      return From_Unsigned_Word (Result);
   end Word_At;

   function Get_Word
     (Context : in out Exec_Context; Stream : Stream_Info;
      Num_Bytes : Positive := 8; Is_Signed : Boolean := True)
      return Word_Type;
   --  Read one scalar value

   function Get_Word
     (Context : in out Exec_Context; Stream : Stream_Info;
      Num_Bytes : Positive := 8; Is_Signed : Boolean := True)
      return Word_Type
   is
      Buf : Buffer;
   begin
      Fill (Context, Stream, Buf, Num_Bytes);
      return Word_At (Buf, 1, Num_Bytes, Is_Signed);
   end Get_Word;

   -----------
   -- Types --
   -----------

   function Size_In_Stream (Bytes : Integer) return Positive is
     (if Bytes = 0 then 8 else abs Bytes);
   --  Bytes is a Stream_Bytes of a type descriptor

   function Scalar_Bytes (Type_Desc : Non_Op_Map_Type_Ptr) return Integer;
   --  Return the first Stream_Bytes that is known of the type or the types
   --  that it is a wrapper of

   function Scalar_Bytes (Type_Desc : Non_Op_Map_Type_Ptr) return Integer is
      Desc : Non_Op_Map_Type_Ptr := Type_Desc;
   begin
      while Desc.Stream_Bytes = 0 and then Desc.Is_Wrapper loop
         Desc := Skip_Over_Op_Map (Desc.Components (1).Type_Desc);
      end loop;
      return Desc.Stream_Bytes;
   end Scalar_Bytes;

   function Component_Address (Obj : Word_Type; Index : Positive)
     return Word_Ptr is
     (Virtual_To_Physical_Address
        (Obj + Large_Obj_Header_Size + Offset_Within_Area (Index - 1)));

   function Component (Obj : Word_Type; Index : Positive) return Word_Type is
     (Component_Address (Obj, Index).all);

   function Component_Type
     (Desc : Non_Op_Map_Type_Ptr; Index : Positive)
      return Non_Op_Map_Type_Ptr is
     (Skip_Over_Op_Map (Desc.Components (Index).Type_Desc));

   function Is_Array_Type (Desc : Non_Op_Map_Type_Ptr) return Boolean is
   --  Return True for an Array_Types.Array_Type, or for a type derived from
   --  it, which is a record with bounds and a Basic_Array.  Its Type_Kind is
   --  not set until the first array of the type is created.
     (Desc.Num_Components = 2
        and then
          (Component_Type (Desc, 2).Type_Kind = Basic_Array_Kind
             or else Ada.Strings.Fixed.Index
               (Strings.To_String (Component_Type (Desc, 2).Name),
                "Basic_Array") > 0));

   function Tagged_Parent (Desc : Non_Op_Map_Type_Ptr)
     return Non_Op_Map_Type_Ptr is
     (if Desc.Is_Tagged and then Desc.Parent_Type /= null
        and then Desc.Parent_Type.Is_Tagged
      then Desc.Parent_Type else null);

   function Num_Hidden_Discriminants (Desc : Non_Op_Map_Type_Ptr)
     return Natural is
   --  Return the number of discriminants if they have no defaults.  These are
   --  not read or written by T'Read and T'Write.
     (if Desc.Has_Default_Discriminants then 0 else Desc.Num_Discriminants);

   function Actual_Type
     (Value : Word_Type; Desc : Non_Op_Map_Type_Ptr)
      return Non_Op_Map_Type_Ptr is
   --  Return the type of the object within Value, which is class-wide if
   --  Desc is
     (if not Desc.Is_Polymorphic then Desc
      elsif Large_Obj_Type_Desc (Value).Root_Type_Desc = null
      then raise Program_Error
      else Skip_Over_Op_Map (Large_Obj_Type_Desc (Value).Root_Type_Desc));

   procedure Call_User_Op
     (Context : in out Exec_Context; Desc : Non_Op_Map_Type_Ptr;
      Op : Stream_Op; Params : Word_Ptr);

   procedure Call_User_Op
     (Context : in out Exec_Context; Desc : Non_Op_Map_Type_Ptr;
      Op : Stream_Op; Params : Word_Ptr) is
   begin
      Execute_Compiled_Nth_Op_Of_Type
        (Context,
         Params      => Params,
         Static_Link => To_Type_Desc (Desc),
         Target_Base => Type_Area,
         Op_Index    => Desc.Stream_Ops (Op));
   end Call_User_Op;

   function Is_Present
     (Context : in out Exec_Context; Desc : Non_Op_Map_Type_Ptr;
      Object : Word_Type; I : Positive) return Boolean;
   --  Return False if component I of Object belongs to another variant

   function Is_Present
     (Context : in out Exec_Context; Desc : Non_Op_Map_Type_Ptr;
      Object : Word_Type; I : Positive) return Boolean is
   begin
      if Desc.Present_Op = 0 then
         return True;
      end if;
      declare
         Params : Param_Array (0 .. Desc.Num_Discriminants + 2);
      begin
         Params (0) := 0;
         for D in 1 .. Desc.Num_Discriminants loop
            Params (D) := Component (Object, D);
         end loop;
         Params (Params'Last - 1) := Word_Type (I - Desc.Num_Discriminants);
         Params (Params'Last) := Object;
         Execute_Compiled_Nth_Op_Of_Type
           (Context,
            Params      => Params (0)'Unchecked_Access,
            Static_Link => To_Type_Desc (Desc),
            Target_Base => Type_Area,
            Op_Index    => Desc.Present_Op);
         return Params (0) /= 0;
      end;
   end Is_Present;

   ------------
   -- Output --
   ------------

   procedure Write_Value
     (Context : in out Exec_Context; Stream : Stream_Info;
      Buf : in out Buffer; Value : Word_Type; Type_Desc : Non_Op_Map_Type_Ptr);
   --  T'Write.  Nothing is written for a large null, which is a component of
   --  a variant that is not there.

   procedure Write_Components
     (Context : in out Exec_Context; Stream : Stream_Info;
      Buf : in out Buffer; Value : Word_Type; Desc : Non_Op_Map_Type_Ptr);
   --  Write the components of a record that belong to Desc, which is its
   --  type, or an ancestor of it

   procedure Write_Components
     (Context : in out Exec_Context; Stream : Stream_Info;
      Buf : in out Buffer; Value : Word_Type; Desc : Non_Op_Map_Type_Ptr)
   is
      Parent : constant Non_Op_Map_Type_Ptr := Tagged_Parent (Desc);
      First  : Positive := Num_Hidden_Discriminants (Desc) + 1;
   begin
      if Parent /= null then
         if Parent.Stream_Ops (Write_Op) /= 0 then
            Flush (Context, Stream, Buf);
            declare
               Params : Param_Array := (Stream.Access_Value, Value);
            begin
               Call_User_Op (Context, Parent, Write_Op, Params (0)'Unchecked_Access);
            end;
         else
            Write_Components (Context, Stream, Buf, Value, Parent);
         end if;
         First := Parent.Num_Components + 1;
      end if;
      for I in First .. Desc.Num_Components loop
         if I <= Desc.Num_Discriminants
           or else Is_Present (Context, Desc, Value, I)
         then
            Write_Value
              (Context, Stream, Buf, Component (Value, I),
               Component_Type (Desc, I));
         end if;
      end loop;
   end Write_Components;

   procedure Write_Value
     (Context : in out Exec_Context; Stream : Stream_Info;
      Buf : in out Buffer; Value : Word_Type; Type_Desc : Non_Op_Map_Type_Ptr)
   is
      Desc : Non_Op_Map_Type_Ptr := Type_Desc;
   begin
      loop
         if not Is_Small (Desc) and then Is_Large_Null (Value) then
            return;
         elsif Desc.Stream_Ops (Write_Op) /= 0 then
            Flush (Context, Stream, Buf);
            declare
               Params : Param_Array := (Stream.Access_Value, Value);
            begin
               Call_User_Op (Context, Desc, Write_Op, Params (0)'Unchecked_Access);
            end;
            return;
         end if;
         exit when not Desc.Is_Wrapper;
         --  It is represented by its only component
         if Num_Hidden_Discriminants (Desc) = 1 then
            return;
         end if;
         Desc := Component_Type (Desc, 1);
      end loop;

      if Desc.Is_Polymorphic then
         Write_Value
           (Context, Stream, Buf, Component (Value, 1),
            Actual_Type (Value, Desc));
      elsif Is_Small (Desc) then
         Put_Word (Context, Stream, Buf, Value, Size_In_Stream (Scalar_Bytes (Type_Desc)));
      elsif Is_Special_Large_Value (Value) then
         raise Program_Error with "stream attribute of an unusual type";
      elsif Is_Array_Type (Desc) then
         declare
            Data      : constant Word_Type := Component (Value, 2);
            Elem_Type : constant Non_Op_Map_Type_Ptr :=
              Basic_Array_Comp_Type (Component_Type (Desc, 2));
         begin
            for I in 1 .. Integer (Component (Data, 1)) loop
               Write_Value
                 (Context, Stream, Buf, Component (Data, I + 1), Elem_Type);
            end loop;
         end;
      else
         Write_Components (Context, Stream, Buf, Value, Desc);
      end if;
   end Write_Value;

   procedure Output_Value
     (Context : in out Exec_Context; Stream : Stream_Info;
      Buf : in out Buffer; Value : Word_Type; Type_Desc : Non_Op_Map_Type_Ptr;
      Rows : Natural := 0);
   --  T'Output.  If T is an unconstrained multidimensional array type, Rows
   --  is the number of dimensions after the first.

   procedure Output_Value
     (Context : in out Exec_Context; Stream : Stream_Info;
      Buf : in out Buffer; Value : Word_Type; Type_Desc : Non_Op_Map_Type_Ptr;
      Rows : Natural := 0)
   is
      Desc : Non_Op_Map_Type_Ptr := Type_Desc;
   begin
      if Desc.Stream_Ops (Output_Op) /= 0 then
         Flush (Context, Stream, Buf);
         declare
            Params : Param_Array := (Stream.Access_Value, Value);
         begin
            Call_User_Op (Context, Desc, Output_Op, Params (0)'Unchecked_Access);
         end;
         return;
      elsif Desc.Is_Polymorphic then
         Desc := Actual_Type (Value, Type_Desc);
         Flush (Context, Stream, Buf);
         declare
            Params : Param_Array :=
              (To_Address (Stream.Object), Word_Type (Desc.Index));
         begin
            Call_Stream (Context, Stream, Put_Tag_Op, Params (0)'Unchecked_Access);
         end;
         Output_Value (Context, Stream, Buf, Component (Value, 1), Desc);
         return;
      elsif Is_Array_Type (Desc) and then not Is_Large_Null (Value) then
         declare
            Row      : Word_Type := Value;
            Row_Type : Non_Op_Map_Type_Ptr := Desc;
         begin
            for I in 0 .. Rows loop
               Write_Value
                 (Context, Stream, Buf, Component (Row, 1),
                  Component_Type (Row_Type, 1));
               exit when I = Rows;
               Row_Type := Basic_Array_Comp_Type (Component_Type (Row_Type, 2));
               if Component (Component (Row, 2), 1) > 0 then
                  Row := Component (Component (Row, 2), 2);
               end if;
               --  Else the array has no rows, so their bounds are not known,
               --  and those of the array are used instead
            end loop;
         end;
      else
         for I in 1 .. Num_Hidden_Discriminants (Desc) loop
            Write_Value
              (Context, Stream, Buf,
               (if Desc.Is_Wrapper then Value else Component (Value, I)),
               Component_Type (Desc, I));
         end loop;
      end if;
      Write_Value (Context, Stream, Buf, Value, Desc);
   end Output_Value;

   -----------
   -- Input --
   -----------

   procedure Read_Value
     (Context : in out Exec_Context; Stream : Stream_Info;
      Object : Word_Ptr; Type_Desc : Non_Op_Map_Type_Ptr);
   --  T'Read.  Object is the address of the word for the object, which has
   --  its bounds and discriminants already.

   procedure Initialize
     (Context : in out Exec_Context; Desc : Non_Op_Map_Type_Ptr;
      Discriminants : Param_Array; Stg_Rgn : Stg_Rgn_Ptr;
      Result : out Word_Type);
   --  Return a default-initialized record.  Element 0 of Discriminants is not
   --  used.

   procedure Initialize
     (Context : in out Exec_Context; Desc : Non_Op_Map_Type_Ptr;
      Discriminants : Param_Array; Stg_Rgn : Stg_Rgn_Ptr;
      Result : out Word_Type)
   is
      Params : Param_Array := Discriminants;
   begin
      if Desc.Init_Op = 0 then
         Result := Create_Large_Obj (Desc, Stg_Rgn, Context.Server_Index);
         return;
      end if;
      Params (0) := Null_For_Type_Or_Stg_Rgn (To_Type_Desc (Desc), Stg_Rgn);
      Execute_Compiled_Nth_Op_Of_Type
        (Context,
         Params      => Params (0)'Unchecked_Access,
         Static_Link => To_Type_Desc (Desc),
         Target_Base => Type_Area,
         Op_Index    => Desc.Init_Op);
      Result := Params (0);
   end Initialize;

   procedure Read_Discriminants
     (Context : in out Exec_Context; Stream : Stream_Info;
      Desc : Non_Op_Map_Type_Ptr; Values : out Param_Array);

   procedure Read_Discriminants
     (Context : in out Exec_Context; Stream : Stream_Info;
      Desc : Non_Op_Map_Type_Ptr; Values : out Param_Array) is
   begin
      Values (0) := 0;
      for I in 1 .. Desc.Num_Discriminants loop
         Values (I) := 0;
         Read_Value
           (Context, Stream, Values (I)'Unchecked_Access,
            Component_Type (Desc, I));
      end loop;
   end Read_Discriminants;

   function Is_Constrained
     (Value : Word_Type; Desc : Non_Op_Map_Type_Ptr) return Word_Type is
   --  Return the hidden parameter for Value'Constrained of an operation that
   --  the user specified for T'Read.  It is False for a record whose
   --  discriminants have defaults, unless it is marked as constrained.
     (Boolean'Pos
        (not Desc.Has_Default_Discriminants
         or else
           (not Is_Special_Large_Value (Value)
            and then Large_Obj_Lock_Obj (Value) = Constrained_Mark)));

   procedure Read_Components
     (Context : in out Exec_Context; Stream : Stream_Info;
      Object : Word_Ptr; Desc : Non_Op_Map_Type_Ptr);

   procedure Read_Components
     (Context : in out Exec_Context; Stream : Stream_Info;
      Object : Word_Ptr; Desc : Non_Op_Map_Type_Ptr)
   is
      Parent : constant Non_Op_Map_Type_Ptr := Tagged_Parent (Desc);
      First  : Positive := Desc.Num_Discriminants + 1;
   begin
      if Parent /= null then
         if Parent.Stream_Ops (Read_Op) /= 0 then
            declare
               Params : Param_Array :=
                 (Stream.Access_Value, To_Address (Object),
                  Is_Constrained (Object.all, Parent));
            begin
               Call_User_Op (Context, Parent, Read_Op, Params (0)'Unchecked_Access);
            end;
         else
            Read_Components (Context, Stream, Object, Parent);
         end if;
         First := Parent.Num_Components + 1;
      elsif Desc.Has_Default_Discriminants then
         declare
            Values : Param_Array (0 .. Desc.Num_Discriminants);
         begin
            Read_Discriminants (Context, Stream, Desc, Values);
            if (for some I in 1 .. Desc.Num_Discriminants =>
                  Component (Object.all, I) /= Values (I))
            then
               Initialize
                 (Context, Desc, Values, Stg_Rgn_Of_Large_Obj (Object.all),
                  Object.all);
            end if;
         end;
      end if;
      for I in First .. Desc.Num_Components loop
         if Is_Present (Context, Desc, Object.all, I) then
            Read_Value
              (Context, Stream, Component_Address (Object.all, I),
               Component_Type (Desc, I));
         end if;
      end loop;
   end Read_Components;

   procedure Read_Value
     (Context : in out Exec_Context; Stream : Stream_Info;
      Object : Word_Ptr; Type_Desc : Non_Op_Map_Type_Ptr)
   is
      Desc : Non_Op_Map_Type_Ptr := Type_Desc;
   begin
      loop
         if not Is_Small (Desc) and then Is_Large_Null (Object.all) then
            return;
         elsif Desc.Stream_Ops (Read_Op) /= 0 then
            declare
               Params : Param_Array :=
                 (Stream.Access_Value, To_Address (Object),
                  Is_Constrained (Object.all, Desc));
            begin
               Call_User_Op (Context, Desc, Read_Op, Params (0)'Unchecked_Access);
            end;
            return;
         end if;
         exit when not Desc.Is_Wrapper;
         if Num_Hidden_Discriminants (Desc) = 1 then
            return;
         end if;
         Desc := Component_Type (Desc, 1);
      end loop;

      if Desc.Is_Polymorphic then
         Read_Value
           (Context, Stream, Component_Address (Object.all, 1),
            Actual_Type (Object.all, Desc));
      elsif Is_Small (Desc) then
         Object.all := Get_Word
           (Context, Stream, Size_In_Stream (Scalar_Bytes (Type_Desc)), Scalar_Bytes (Type_Desc) <= 0);
      elsif Is_Special_Large_Value (Object.all) then
         raise Program_Error with "stream attribute of an unusual type";
      elsif Is_Array_Type (Desc) then
         declare
            Data      : constant Word_Type := Component (Object.all, 2);
            Length    : constant Natural := Natural (Component (Data, 1));
            Elem_Type : constant Non_Op_Map_Type_Ptr :=
              Basic_Array_Comp_Type (Component_Type (Desc, 2));
         begin
            if Is_Small (Elem_Type)
              and then Elem_Type.Stream_Ops (Read_Op) = 0
              and then (not Elem_Type.Is_Wrapper
                          or else Elem_Type.Stream_Bytes /= 0)
            then
               --  Read many of them at a time
               declare
                  Bytes : constant Integer := Scalar_Bytes (Elem_Type);
                  Size  : constant Positive := Size_In_Stream (Bytes);
                  Buf   : Buffer;
                  Done  : Natural := 0;
                  Count : Natural;
               begin
                  while Done < Length loop
                     Count := Natural'Min
                       (Length - Done, Max_Buffer / Size);
                     Fill (Context, Stream, Buf, Count * Size);
                     for I in 1 .. Count loop
                        Component_Address (Data, Done + I + 1).all := Word_At
                          (Buf, (I - 1) * Size + 1, Size,
                           Bytes <= 0);
                     end loop;
                     Done := Done + Count;
                  end loop;
               end;
            else
               for I in 1 .. Length loop
                  Read_Value
                    (Context, Stream, Component_Address (Data, I + 1),
                     Elem_Type);
               end loop;
            end if;
         end;
      else
         Read_Components (Context, Stream, Object, Desc);
      end if;
   end Read_Value;

   function Copy_Of
     (Context : in out Exec_Context; Desc : Non_Op_Map_Type_Ptr;
      Value : Word_Type; Stg_Rgn : Stg_Rgn_Ptr) return Word_Type is
     (if Is_Small (Desc) then Value
      else Copy_Object
        (Context, To_Type_Desc (Desc), Value, Null_For_Stg_Rgn (Stg_Rgn)));

   procedure Input_Value
     (Context : in out Exec_Context; Stream : Stream_Info;
      Prototype : Word_Type; Type_Desc : Non_Op_Map_Type_Ptr;
      Stg_Rgn : Stg_Rgn_Ptr; Result : out Word_Type; Rows : Natural := 0);
   --  T'Input.  Rows is as for Output_Value.  Prototype is an array with one
   --  component if T is an array type, a default-initialized object if T has no such thing as Init_Op,
   --  and otherwise it is not used.

   procedure Input_Value
     (Context : in out Exec_Context; Stream : Stream_Info;
      Prototype : Word_Type; Type_Desc : Non_Op_Map_Type_Ptr;
      Stg_Rgn : Stg_Rgn_Ptr; Result : out Word_Type; Rows : Natural := 0)
   is
      Desc : Non_Op_Map_Type_Ptr := Type_Desc;
      Temp : aliased Word_Type;

      Bounds : Param_Array (0 .. Rows) := (others => 0);
      --  For each dimension

      function New_Array
        (Prototype : Word_Type; Desc : Non_Op_Map_Type_Ptr;
         Dimension : Natural) return Word_Type is
      --  Return an array like Prototype with the given bounds
         Result    : constant Word_Type :=
           Create_Large_Obj (Desc, Stg_Rgn, Context.Server_Index);
         Its_Bounds : constant Word_Type := Copy_Of
           (Context, Component_Type (Desc, 1), Bounds (Dimension), Stg_Rgn);
         First     : constant Word_Type := Component (Its_Bounds, 1);
         Last      : constant Word_Type := Component (Its_Bounds, 2);
         Length    : constant Natural :=
           (if Last < First then 0 else Natural (Last - First) + 1);
         Data_Type : constant Non_Op_Map_Type_Ptr := Component_Type (Desc, 2);
         Elem_Type : constant Non_Op_Map_Type_Ptr :=
           Basic_Array_Comp_Type (Data_Type);
         Old_Data  : constant Word_Type := Component (Prototype, 2);
      begin
         Component_Address (Result, 1).all := Its_Bounds;
         Component_Address (Result, 2).all := Create_Basic_Array_Obj
           (Data_Type, Length, Stg_Rgn, Context.Server_Index);
         if not Is_Small (Elem_Type) and then Component (Old_Data, 1) > 0 then
            for I in 1 .. Length loop
               Component_Address (Component (Result, 2), I + 1).all :=
                 (if Dimension < Rows
                  then New_Array
                    (Component (Old_Data, 2), Elem_Type, Dimension + 1)
                  else Copy_Of
                    (Context, Elem_Type, Component (Old_Data, 2), Stg_Rgn));
            end loop;
         end if;
         return Result;
      end New_Array;
   begin
      if Desc.Stream_Ops (Input_Op) /= 0 then
         declare
            Params : Param_Array :=
              (Null_For_Type_Or_Stg_Rgn (To_Type_Desc (Desc), Stg_Rgn),
               Stream.Access_Value);
         begin
            Call_User_Op (Context, Desc, Input_Op, Params (0)'Unchecked_Access);
            Result := Params (0);
         end;
         return;
      elsif Desc.Is_Polymorphic then
         declare
            Params : Param_Array :=
              (0, To_Address (Stream.Object),
               Word_Type
                 (Skip_Over_Op_Map (Desc.Root_Type_Desc).Index));
         begin
            Call_Stream (Context, Stream, Get_Tag_Op, Params (0)'Unchecked_Access);
            Desc := To_Type_Desc (Type_Index (Params (0)));
         end;
         Input_Value
           (Context, Stream, Prototype, Desc, Stg_Rgn, Temp);
         Create_Polymorphic_Obj
           (Context, Stg_Rgn, Temp'Unchecked_Access,
            Skip_Over_Op_Map
              (Heap.Class_View (To_Type_Desc (Desc),
                                To_Type_Desc (Type_Desc))));
         Result := Temp;
         return;
      elsif Is_Array_Type (Desc) then
         declare
            Row      : Word_Type := Prototype;
            Row_Type : Non_Op_Map_Type_Ptr := Desc;
         begin
            for I in Bounds'Range loop
               Bounds (I) := Copy_Of
                 (Context, Component_Type (Row_Type, 1), Component (Row, 1),
                  Stg_Rgn);
               Read_Value
                 (Context, Stream, Bounds (I)'Unchecked_Access,
                  Component_Type (Row_Type, 1));
               exit when I = Rows;
               Row_Type := Basic_Array_Comp_Type (Component_Type (Row_Type, 2));
               Row := Component (Component (Row, 2), 2);
            end loop;
            Temp := New_Array (Prototype, Desc, 0);
         end;
      elsif Is_Small (Desc) then
         Temp := Desc.Null_Value;
      elsif Desc.Num_Discriminants > 0 then
         declare
            Values : Param_Array (0 .. Desc.Num_Discriminants) := (others => 0);
         begin
            if Desc.Has_Default_Discriminants then
               --  Read_Value reads them
               Temp := Copy_Of (Context, Desc, Prototype, Stg_Rgn);
            else
               Read_Discriminants (Context, Stream, Desc, Values);
               Initialize (Context, Desc, Values, Stg_Rgn, Temp);
            end if;
         end;
      elsif Is_Large_Null (Prototype) or else Desc /= Type_Desc then
         Initialize (Context, Desc, (0 => 0), Stg_Rgn, Temp);
      else
         Temp := Copy_Of (Context, Desc, Prototype, Stg_Rgn);
      end if;
      Read_Value (Context, Stream, Temp'Unchecked_Access, Desc);
      Result := Temp;
   end Input_Value;

   --------------
   -- Builtins --
   --------------

   --  Static_Link is the instance of A2X.Core.Stream_Support, and its first
   --  parameter is the type T.

   procedure Stream_Write
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func "write" (Stream : Access_Type; Item : Its_Type)
   pragma Export (Ada, Stream_Write, "_psc_stream_write");

   procedure Stream_Write
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Stream : constant Stream_Info := Make_Stream (Fetch_Word (Params, 0));
      Buf    : Buffer;
   begin
      Write_Value
        (Context, Stream, Buf, Fetch_Word (Params, 1), Skip_Over_Op_Map
           (Get_Formal_Type_Or_Op_Map (Static_Link, 1)));
      Flush (Context, Stream, Buf);
   end Stream_Write;

   procedure Stream_Output
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func "output" (Stream : Access_Type; Item : Its_Type; Rows : Integer)
   pragma Export (Ada, Stream_Output, "_psc_stream_output");

   procedure Stream_Output
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Stream : constant Stream_Info := Make_Stream (Fetch_Word (Params, 0));
      Buf    : Buffer;
   begin
      Output_Value
        (Context, Stream, Buf, Fetch_Word (Params, 1), Skip_Over_Op_Map
           (Get_Formal_Type_Or_Op_Map (Static_Link, 1)),
         Rows => Natural (Fetch_Word (Params, 2)));
      Flush (Context, Stream, Buf);
   end Stream_Output;

   procedure Stream_Read
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func "read" (Stream : Access_Type; var Item : Its_Type)
   pragma Export (Ada, Stream_Read, "_psc_stream_read");

   procedure Stream_Read
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Stream : constant Stream_Info := Make_Stream (Fetch_Word (Params, 0));
   begin
      Read_Value
        (Context, Stream, Fetch_Word_Ptr (Params, 1), Skip_Over_Op_Map
           (Get_Formal_Type_Or_Op_Map (Static_Link, 1)));
   end Stream_Read;

   procedure Stream_Input
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func "input" (Stream : Access_Type; Prototype : optional Its_Type;
   --    Rows : Integer) -> Its_Type
   pragma Export (Ada, Stream_Input, "_psc_stream_input");

   procedure Stream_Input
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Desc    : constant Non_Op_Map_Type_Ptr := Skip_Over_Op_Map
        (Get_Formal_Type_Or_Op_Map (Static_Link, 1));
      Stream  : constant Stream_Info := Make_Stream (Fetch_Word (Params, 1));
      Stg_Rgn : constant Stg_Rgn_Ptr :=
        (if Is_Small (Desc) then null
         else Stg_Rgn_Of_Large_Obj (Fetch_Word (Params, 0)));
      Result  : Word_Type;
   begin
      Input_Value
        (Context, Stream, Fetch_Word (Params, 2), Desc, Stg_Rgn, Result,
         Rows => Natural (Fetch_Word (Params, 3)));
      Store_Word (Params, 0, Result);
   end Stream_Input;

   procedure Stream_Get_Byte
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Get_Byte (Buffer, Index : Integer) -> Integer
   pragma Export (Ada, Stream_Get_Byte, "_psc_stream_get_byte");

   procedure Stream_Get_Byte
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
   begin
      Store_Word
        (Params, 0,
         Word_Type (To_Buffer (Fetch_Word (Params, 1)).Bytes
           (Positive (Fetch_Word (Params, 2)))));
   end Stream_Get_Byte;

   procedure Stream_Put_Byte
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Put_Byte (Buffer, Index, Value : Integer)
   pragma Export (Ada, Stream_Put_Byte, "_psc_stream_put_byte");

   procedure Stream_Put_Byte
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
   begin
      To_Buffer (Fetch_Word (Params, 0)).Bytes
        (Positive (Fetch_Word (Params, 1))) := Byte (Fetch_Word (Params, 2));
   end Stream_Put_Byte;

   -------------------
   -- File builtins --
   -------------------

   --  For Ada.Streams.Stream_IO (lib/ada_rts/ada-streams-stream_io.adb).
   --  The conventions for file numbers and errors are those of
   --  PSC.Interpreter.Host_IO.

   package SIO renames Ada.Streams.Stream_IO;
   use type SIO.Count;

   type File_Operation is
     (Op_Is_Open, Op_Mode, Op_Close, Op_Delete, Op_Reset, Op_Flush,
      Op_Index, Op_Size, Op_Set_Index, Op_End_Of_File, Op_Set_Mode,
      Op_Buffer);
   --  The values must match those in ada-streams-stream_io.adb

   type Stream_File is limited record
      File : SIO.File_Type;
      Buf  : aliased Buffer;
      --  For Read and Write with an array
   end record;
   type Stream_File_Ptr is access Stream_File;

   package File_Vectors is new
     Ada.Containers.Vectors (Positive, Stream_File_Ptr);
   Files : File_Vectors.Vector;
   --  A closed file's number is used again

   function File (Number : Word_Type) return Stream_File_Ptr;
   --  Return the open file with the given number, or raise Status_Error

   function File (Number : Word_Type) return Stream_File_Ptr is
   begin
      if Number < 1 or else Number > Word_Type (Files.Last_Index)
        or else not SIO.Is_Open (Files (Integer (Number)).File)
      then
         raise SIO.Status_Error;
      end if;
      return Files (Integer (Number));
   end File;

   procedure Stream_Open_File
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Open_Stream_File (Create, Mode : Integer;
   --    Name, Form : Univ_String) -> Integer
   pragma Export (Ada, Stream_Open_File, "_psc_stream_open_file");

   procedure Stream_Open_File
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Mode   : constant SIO.File_Mode :=
        SIO.File_Mode'Val (Fetch_Word (Params, 2));
      Name   : constant String := Text_Param (Params, 3);
      Form   : constant String := Text_Param (Params, 4);
      Number : Natural := 0;
   begin
      GNAT.Task_Lock.Lock;
      for I in 1 .. Files.Last_Index loop
         if not SIO.Is_Open (Files (I).File) then
            Number := I;
         end if;
      end loop;
      if Number = 0 then
         Files.Append (new Stream_File);
         Number := Files.Last_Index;
      end if;
      if Fetch_Word (Params, 1) = 1 then
         SIO.Create (Files (Number).File, Mode, Name, Form);
      else
         SIO.Open (Files (Number).File, Mode, Name, Form);
      end if;
      Store_Word (Params, 0, Word_Type (Number));
      GNAT.Task_Lock.Unlock;
   exception
      when E : others =>
         GNAT.Task_Lock.Unlock;
         Return_Error (Params, Status_Of (E));
   end Stream_Open_File;

   procedure Stream_File_Operation
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Stream_File_Operation (File, Op, Arg : Integer) -> Integer
   pragma Export (Ada, Stream_File_Operation, "_psc_stream_file_operation");

   procedure Stream_File_Operation
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Number : constant Word_Type := Fetch_Word (Params, 1);
      Op     : constant File_Operation :=
        File_Operation'Val (Fetch_Word (Params, 2));
      Arg    : constant Word_Type := Fetch_Word (Params, 3);
      Result : Word_Type := 0;
      F      : Stream_File_Ptr;
   begin
      GNAT.Task_Lock.Lock;
      if Op = Op_Is_Open then
         Result := Boolean'Pos
           (Number in 1 .. Word_Type (Files.Last_Index)
             and then SIO.Is_Open (Files (Integer (Number)).File));
      else
         F := File (Number);
         case Op is
            when Op_Is_Open =>
               null;
            when Op_Mode =>
               Result := SIO.File_Mode'Pos (SIO.Mode (F.File));
            when Op_Close =>
               SIO.Close (F.File);
            when Op_Delete =>
               SIO.Delete (F.File);
            when Op_Reset =>
               if Arg < 0 then
                  SIO.Reset (F.File);
               else
                  SIO.Reset (F.File, SIO.File_Mode'Val (Arg));
               end if;
            when Op_Flush =>
               SIO.Flush (F.File);
            when Op_Index =>
               Result := Word_Type (SIO.Index (F.File));
            when Op_Size =>
               Result := Word_Type (SIO.Size (F.File));
            when Op_Set_Index =>
               SIO.Set_Index (F.File, SIO.Positive_Count (Arg));
            when Op_End_Of_File =>
               Result := Boolean'Pos (SIO.End_Of_File (F.File));
            when Op_Set_Mode =>
               SIO.Set_Mode (F.File, SIO.File_Mode'Val (Arg));
            when Op_Buffer =>
               Result := Address_Of (F.Buf);
         end case;
      end if;
      Store_Word (Params, 0, Result);
      GNAT.Task_Lock.Unlock;
   exception
      when E : others =>
         GNAT.Task_Lock.Unlock;
         Return_Error (Params, Status_Of (E));
   end Stream_File_Operation;

   procedure Stream_File_Text
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Stream_File_Text (File, Which : Integer) -> Univ_String
   pragma Export (Ada, Stream_File_Text, "_psc_stream_file_text");

   procedure Stream_File_Text
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      F : Stream_File_Ptr;
   begin
      GNAT.Task_Lock.Lock;
      F := File (Fetch_Word (Params, 1));
      Return_Text
        (Params,
         (if Fetch_Word (Params, 2) = 0 then SIO.Name (F.File)
          else SIO.Form (F.File)));
      GNAT.Task_Lock.Unlock;
   exception
      when E : others =>
         GNAT.Task_Lock.Unlock;
         Return_Text (Params, "", Status_Of (E));
   end Stream_File_Text;

   procedure Stream_File_Read
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Read_Stream_File (File, Buffer, Count : Integer) -> Integer
   pragma Export (Ada, Stream_File_Read, "_psc_stream_file_read");

   procedure Stream_File_Read
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      use Ada.Streams;
      Count : constant Stream_Element_Offset :=
        Stream_Element_Offset (Fetch_Word (Params, 3));
      Item  : Stream_Element_Array (1 .. Count);
      Last  : Stream_Element_Offset;
   begin
      GNAT.Task_Lock.Lock;
      SIO.Read (File (Fetch_Word (Params, 1)).File, Item, Last);
      for I in 1 .. Last loop
         To_Buffer (Fetch_Word (Params, 2)).Bytes (Positive (I)) :=
           Byte (Item (I));
      end loop;
      Store_Word (Params, 0, Word_Type (Last));
      GNAT.Task_Lock.Unlock;
   exception
      when E : others =>
         GNAT.Task_Lock.Unlock;
         Return_Error (Params, Status_Of (E));
   end Stream_File_Read;

   procedure Stream_File_Write
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Write_Stream_File (File, Buffer, Count : Integer) -> Integer
   pragma Export (Ada, Stream_File_Write, "_psc_stream_file_write");

   procedure Stream_File_Write
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      use Ada.Streams;
      Count : constant Stream_Element_Offset :=
        Stream_Element_Offset (Fetch_Word (Params, 3));
      Item  : Stream_Element_Array (1 .. Count);
   begin
      GNAT.Task_Lock.Lock;
      for I in Item'Range loop
         Item (I) := Stream_Element
           (To_Buffer (Fetch_Word (Params, 2)).Bytes (Positive (I)));
      end loop;
      SIO.Write (File (Fetch_Word (Params, 1)).File, Item);
      Store_Word (Params, 0, 0);
      GNAT.Task_Lock.Unlock;
   exception
      when E : others =>
         GNAT.Task_Lock.Unlock;
         Return_Error (Params, Status_Of (E));
   end Stream_File_Write;

   procedure Text_Stream_Read
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Read_Byte (File : Integer) -> Integer
   pragma Export (Ada, Text_Stream_Read, "_psc_text_stream_read");

   procedure Text_Stream_Read
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Item : Ada.Streams.Stream_Element_Array (1 .. 1);
      Last : Ada.Streams.Stream_Element_Offset;
      use type Ada.Streams.Stream_Element_Offset;
   begin
      GNAT.Task_Lock.Lock;
      Text_Stream (Fetch_Word (Params, 1)).Read (Item, Last);
      Store_Word
        (Params, 0, (if Last < 1 then -1000 else Word_Type (Item (1))));
      GNAT.Task_Lock.Unlock;
   exception
      when E : others =>
         GNAT.Task_Lock.Unlock;
         Return_Error (Params, Status_Of (E));
   end Text_Stream_Read;

   procedure Text_Stream_Write
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Write_Byte (File, Value : Integer) -> Integer
   pragma Export (Ada, Text_Stream_Write, "_psc_text_stream_write");

   procedure Text_Stream_Write
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
   begin
      GNAT.Task_Lock.Lock;
      Text_Stream (Fetch_Word (Params, 1)).Write
        ((1 => Ada.Streams.Stream_Element (Fetch_Word (Params, 2))));
      Store_Word (Params, 0, 0);
      GNAT.Task_Lock.Unlock;
   exception
      when E : others =>
         GNAT.Task_Lock.Unlock;
         Return_Error (Params, Status_Of (E));
   end Text_Stream_Write;

   use PSC.Strings;
begin
   Builtins.Register_Builtin
     (String_Lookup ("#stream_write"), Stream_Write'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#stream_output"), Stream_Output'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#stream_read"), Stream_Read'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#stream_input"), Stream_Input'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#stream_get_byte"), Stream_Get_Byte'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#stream_put_byte"), Stream_Put_Byte'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#stream_open_file"), Stream_Open_File'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#stream_file_operation"), Stream_File_Operation'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#stream_file_text"), Stream_File_Text'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#stream_file_read"), Stream_File_Read'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#stream_file_write"), Stream_File_Write'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#text_stream_read"), Text_Stream_Read'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#text_stream_write"), Text_Stream_Write'Access);
end PSC.Interpreter.Streams;
