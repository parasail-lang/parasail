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

with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Vectors;
with Ada.Finalization;
with Ada.IO_Exceptions;         use Ada.IO_Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Strings.Unbounded;     use Ada.Strings.Unbounded;
with GNAT.Task_Lock;

with PSC.Interpreter.Builtins;
with PSC.Interpreter.Host_IO;   use PSC.Interpreter.Host_IO;
with PSC.Strings;
with PSC.Univ_Strings;
pragma Elaborate (PSC.Interpreter.Builtins);
pragma Elaborate (PSC.Strings);

package body PSC.Interpreter.Element_IO is

   use Type_Descriptor_Ops;
   package SIO renames Ada.Streams.Stream_IO;

   --  The values below must match lib/ada_rts/host_io.ads

   type Element_File_Mode is (In_File, Inout_File, Out_File, Append_File);

   type Element_Operation is
     (Op_Is_Open, Op_Mode, Op_Close, Op_Delete, Op_Reset, Op_Flush,
      Op_Index, Op_Size, Op_Set_Index, Op_End_Of_File, Op_Advance);

   package Element_Vectors is new
     Ada.Containers.Indefinite_Vectors (Positive, String);

   type Element_File is record
      File       : SIO.File_Type;
      Mode       : Element_File_Mode := In_File;
      Elements   : Element_Vectors.Vector;
      Next       : Positive := 1;
      --  Index of the element to be read or written next
      Is_Changed : Boolean := False;
      Is_Direct  : Boolean := False;
   end record;

   type Element_File_Ptr is access Element_File;

   package File_Vectors is new
     Ada.Containers.Vectors (Positive, Element_File_Ptr);
   Files : File_Vectors.Vector;
   --  A closed file's number is used again

   subtype Word_Image is String (1 .. 8);
   function To_Image (Word : Word_Type) return Word_Image;
   --  Return the bytes of Word, the lowest one first

   function To_Image (Word : Word_Type) return Word_Image is
      Rest : Unsigned_Word_Type := To_Unsigned_Word (Word);
   begin
      return Result : Word_Image do
         for Byte of Result loop
            Byte := Character'Val (Rest mod 256);
            Rest := Rest / 256;
         end loop;
      end return;
   end To_Image;

   function To_Word (Image : Word_Image) return Word_Type;
   --  The inverse of To_Image

   function To_Word (Image : Word_Image) return Word_Type is
      Result : Unsigned_Word_Type := 0;
   begin
      for Byte of reverse Image loop
         Result := Result * 256 + Character'Pos (Byte);
      end loop;
      return From_Unsigned_Word (Result);
   end To_Word;

   ----------------
   -- Load, Save --
   ----------------

   procedure Load (F : in out Element_File);
   --  Read the elements from the external file

   procedure Load (F : in out Element_File) is
      Stream : constant SIO.Stream_Access := SIO.Stream (F.File);

      function Next_Number return Natural;
      --  Read a number of things that follow

      function Next_Number return Natural is
         Image : Word_Image;
         use type SIO.Count;
      begin
         Word_Image'Read (Stream, Image);
         if To_Word (Image) not in
           0 .. Word_Type (SIO.Size (F.File) - SIO.Index (F.File) + 1)
         then
            raise Use_Error;  --  Not written by Save
         end if;
         return Natural (To_Word (Image));
      end Next_Number;

   begin
      F.Elements.Clear;
      if SIO.End_Of_File (F.File) then
         return;
      end if;
      for I in 1 .. Next_Number loop
         declare
            Element : String (1 .. Next_Number);
         begin
            String'Read (Stream, Element);
            F.Elements.Append (Element);
         end;
      end loop;
   exception
      when End_Error =>
         raise Use_Error;
   end Load;

   procedure Save (F : in out Element_File);
   --  Write the elements to the external file, if they have changed

   procedure Save (F : in out Element_File) is
      Stream : SIO.Stream_Access;
   begin
      if not F.Is_Changed then
         return;
      end if;
      SIO.Reset (F.File, SIO.Out_File);
      Stream := SIO.Stream (F.File);
      Word_Image'Write (Stream, To_Image (Word_Type (F.Elements.Length)));
      --  Anything after this many elements is left from an earlier version,
      --  since Reset does not truncate the file
      for Element of F.Elements loop
         Word_Image'Write (Stream, To_Image (Word_Type'(Element'Length)));
         String'Write (Stream, Element);
      end loop;
      SIO.Flush (F.File);
      F.Is_Changed := False;
   end Save;

   type File_Closer is new Ada.Finalization.Limited_Controlled
     with null record;

   overriding procedure Finalize (Closer : in out File_Closer);
   --  Save the files that are still open when the program ends

   overriding procedure Finalize (Closer : in out File_Closer) is
   begin
      for F of Files loop
         if F /= null and then SIO.Is_Open (F.File) then
            Save (F.all);
         end if;
      end loop;
   exception
      when others =>
         null;  --  Too late to complain
   end Finalize;

   Closer : File_Closer;
   pragma Unreferenced (Closer);

   function File (Number : Word_Type) return Element_File_Ptr;
   --  Return the open file with the given number, or raise Status_Error

   function File (Number : Word_Type) return Element_File_Ptr is
   begin
      if Number < 1 or else Number > Word_Type (Files.Last_Index)
        or else not SIO.Is_Open (Files (Integer (Number)).File)
      then
         raise Status_Error;
      end if;
      return Files (Integer (Number));
   end File;

   --------------------
   -- Encode, Decode --
   --------------------

   --  A value of a small type is represented by its 8 bytes.  Any other
   --  value starts with one of these characters.
   Null_Mark   : constant Character := 'N';
   String_Mark : constant Character := 'S';  --  length, bytes
   Array_Mark  : constant Character := 'A';  --  length, elements
   Record_Mark : constant Character := 'R';  --  number of components, them

   function Is_Basic_Array (Desc : Non_Op_Map_Type_Ptr) return Boolean is
   --  Type_Kind is not set until the first array of the type is created
     (Desc.Type_Kind = Basic_Array_Kind
       or else
         (Desc.Type_Kind = Normal_Kind
           and then Index
             (To_Unbounded_String (Strings.To_String (Desc.Name)),
              "Basic_Array") > 0));

   procedure Encode
     (Value : Word_Type; Type_Desc : Non_Op_Map_Type_Ptr;
      Result : in out Unbounded_String);
   --  Append the representation of Value to Result.  Raise Use_Error if the
   --  type is class-wide.

   procedure Encode
     (Value : Word_Type; Type_Desc : Non_Op_Map_Type_Ptr;
      Result : in out Unbounded_String)
   is
      Desc : constant Non_Op_Map_Type_Ptr :=
        Unwrapped_Type_Desc (Type_Desc);

      function Component (Index : Positive) return Word_Type is
        (Content_Of_Virtual_Address
           (Value + Large_Obj_Header_Size + Offset_Within_Area (Index - 1)));
   begin
      if Is_Small (Desc) then
         Append (Result, To_Image (Value));
      elsif Is_Large_Null (Value) then
         Append (Result, Null_Mark);
      elsif Desc.Type_Kind = Univ_String_Kind then
         declare
            Text : constant String := Univ_Strings.To_String
              (Univ_Strings.From_Word_Type (Value));
         begin
            Append (Result, String_Mark
                      & To_Image (Word_Type'(Text'Length)) & Text);
         end;
      elsif Desc.Is_Polymorphic or else Is_Special_Large_Value (Value) then
         raise Use_Error;
      elsif Is_Basic_Array (Desc) then
         --  The first word is the length
         Append (Result, Array_Mark & To_Image (Component (1)));
         for I in 1 .. Integer (Component (1)) loop
            Encode (Component (I + 1), Basic_Array_Comp_Type (Desc), Result);
         end loop;
      else
         Append
           (Result, Record_Mark & To_Image (Word_Type (Desc.Num_Components)));
         for I in 1 .. Desc.Num_Components loop
            Encode
              (Component (I),
               Skip_Over_Op_Map (Desc.Components (I).Type_Desc), Result);
         end loop;
      end if;
   end Encode;

   procedure Decode
     (From : String; Index : in out Positive;
      Type_Desc : Non_Op_Map_Type_Ptr; Stg_Rgn : Stg_Rgn_Ptr;
      Server_Index : Thread_Server_Index; Value : out Word_Type);
   --  Create the value represented by the characters of From that start at
   --  Index, and set Index to what follows them.  Raise Data_Error if they
   --  do not represent a value of the type.

   procedure Decode
     (From : String; Index : in out Positive;
      Type_Desc : Non_Op_Map_Type_Ptr; Stg_Rgn : Stg_Rgn_Ptr;
      Server_Index : Thread_Server_Index; Value : out Word_Type)
   is
      Desc : constant Non_Op_Map_Type_Ptr :=
        Unwrapped_Type_Desc (Type_Desc);
      Mark : Character;

      function Next_Word return Word_Type;
      --  Return the next 8 bytes as a word

      function Next_Word return Word_Type is
      begin
         if From'Last - Index + 1 < 8 then
            raise Data_Error;
         end if;
         Index := Index + 8;
         return To_Word (From (Index - 8 .. Index - 1));
      end Next_Word;

      function Next_Length return Natural;
      --  Return the next word, which is the number of things that follow

      function Next_Length return Natural is
         Result : constant Word_Type := Next_Word;
      begin
         if Result < 0 or else Result > Word_Type (From'Last - Index + 1)
         then
            raise Data_Error;
         end if;
         return Natural (Result);
      end Next_Length;

      Comp : Word_Type;
   begin
      if Is_Small (Desc) then
         Value := Next_Word;
         return;
      elsif Index > From'Last then
         raise Data_Error;
      end if;

      Mark := From (Index);
      Index := Index + 1;
      if Mark = Null_Mark then
         Value := Null_For_Stg_Rgn (Stg_Rgn);
      elsif Mark = String_Mark and then Desc.Type_Kind = Univ_String_Kind then
         declare
            Len : constant Natural := Next_Length;
         begin
            Value := Univ_Strings.To_Word_Type
              (Univ_Strings.From_String
                 (From (Index .. Index + Len - 1),
                  Null_For_Rgn => Null_For_Stg_Rgn (Stg_Rgn)));
            Index := Index + Len;
         end;
      elsif Mark = Array_Mark and then Is_Basic_Array (Desc) then
         declare
            Len : constant Natural := Next_Length;
         begin
            Desc.Type_Kind := Basic_Array_Kind;
            --  As in Basic_Array_Create
            Value := Create_Basic_Array_Obj
              (Desc, Len, Stg_Rgn, Server_Index);
            for I in 1 .. Len loop
               Decode
                 (From, Index, Basic_Array_Comp_Type (Desc), Stg_Rgn,
                  Server_Index, Comp);
               Store_Word
                 (Value + Large_Obj_Header_Size + Offset_Within_Area (I),
                  Comp);
            end loop;
         end;
      elsif Mark = Record_Mark and then Desc.Type_Kind = Normal_Kind
        and then not Desc.Is_Polymorphic and then not Is_Basic_Array (Desc)
      then
         if Next_Length /= Desc.Num_Components then
            raise Data_Error;
         end if;
         Value := Create_Large_Obj (Desc, Stg_Rgn, Server_Index);
         for I in 1 .. Desc.Num_Components loop
            Decode
              (From, Index, Skip_Over_Op_Map (Desc.Components (I).Type_Desc),
               Stg_Rgn, Server_Index, Comp);
            Store_Word
              (Value + Large_Obj_Header_Size + Offset_Within_Area (I - 1),
               Comp);
         end loop;
      else
         raise Data_Error;
      end if;
   end Decode;

   -----------------------
   -- Open_Element_File --
   -----------------------

   procedure Open_Element_File
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Open_Element_File (Create, Direct, Mode : Integer;
   --    Name, Form : Univ_String) return Integer
   --  Open a file, or create one if Create is 1, and return its number.
   --  Direct is 1 for a direct file.
   pragma Export (Ada, Open_Element_File, "_psc_host_open_element_file");

   procedure Open_Element_File
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Create_It : constant Boolean := Fetch_Word (Params, 1) = 1;
      Mode      : constant Element_File_Mode :=
        Element_File_Mode'Val (Fetch_Word (Params, 3));
      Name      : constant String := Text_Param (Params, 4);
      Form      : constant String := Text_Param (Params, 5);
      Number    : Natural := 0;
   begin
      GNAT.Task_Lock.Lock;
      for I in 1 .. Files.Last_Index loop
         if not SIO.Is_Open (Files (I).File) then
            Number := I;
         end if;
      end loop;
      if Number = 0 then
         Files.Append (new Element_File);
         Number := Files.Last_Index;
      end if;

      declare
         F : Element_File renames Files (Number).all;
      begin
         F.Is_Direct := Fetch_Word (Params, 2) = 1;
         F.Mode := Mode;
         F.Next := 1;
         F.Is_Changed := False;
         F.Elements.Clear;
         if Create_It then
            SIO.Create (F.File, SIO.Out_File, Name, Form);
         else
            SIO.Open (F.File, SIO.In_File, Name, Form);
            begin
               if Mode = Out_File and then not F.Is_Direct then
                  F.Is_Changed := True;
               else
                  Load (F);
               end if;
            exception
               when others =>
                  SIO.Close (F.File);
                  raise;
            end;
            if Mode = Append_File then
               F.Next := F.Elements.Last_Index + 1;
            end if;
         end if;
      end;
      GNAT.Task_Lock.Unlock;
      Store_Word (Params, 0, Word_Type (Number));
   exception
      when E : others =>
         GNAT.Task_Lock.Unlock;
         Return_Error (Params, Status_Of (E));
   end Open_Element_File;

   ----------------------------
   -- Element_File_Operation --
   ----------------------------

   procedure Element_File_Operation
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Element_File_Operation (File, Op, Arg : Integer) return Integer
   pragma Export
     (Ada, Element_File_Operation, "_psc_host_element_file_operation");

   procedure Element_File_Operation
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Number : constant Word_Type := Fetch_Word (Params, 1);
      Op     : constant Element_Operation :=
        Element_Operation'Val (Fetch_Word (Params, 2));
      Arg    : constant Word_Type := Fetch_Word (Params, 3);
      Result : Word_Type := 0;
      F      : Element_File_Ptr;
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
               Result := Element_File_Mode'Pos (F.Mode);
            when Op_Close =>
               Save (F.all);
               SIO.Close (F.File);
            when Op_Delete =>
               SIO.Delete (F.File);
            when Op_Reset =>
               Save (F.all);
               if Arg >= 0 then
                  F.Mode := Element_File_Mode'Val (Arg);
               end if;
               F.Next := 1;
               if F.Mode = Out_File and then not F.Is_Direct then
                  --  A sequential file is written from the start
                  F.Elements.Clear;
                  F.Is_Changed := True;
               elsif F.Mode = Append_File then
                  F.Next := F.Elements.Last_Index + 1;
               end if;
            when Op_Flush =>
               Save (F.all);
            when Op_Index =>
               Result := Word_Type (F.Next);
            when Op_Size =>
               Result := Word_Type (F.Elements.Last_Index);
            when Op_Set_Index =>
               F.Next := Positive (Arg);
            when Op_End_Of_File =>
               if F.Mode in Out_File | Append_File then
                  raise Mode_Error;
               end if;
               Result := Boolean'Pos (F.Next > F.Elements.Last_Index);
            when Op_Advance =>
               --  Called before Current_Element
               if F.Mode in Out_File | Append_File then
                  raise Mode_Error;
               elsif F.Next > F.Elements.Last_Index then
                  raise End_Error;
               end if;
               Result := Word_Type (F.Next);
               F.Next := F.Next + 1;
         end case;
      end if;
      GNAT.Task_Lock.Unlock;
      Store_Word (Params, 0, Result);
   exception
      when E : others =>
         GNAT.Task_Lock.Unlock;
         Return_Error (Params, Status_Of (E));
   end Element_File_Operation;

   -----------------------
   -- Element_File_Text --
   -----------------------

   procedure Element_File_Text
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Element_File_Text (File, Which : Integer) return Univ_String
   --  Return the name of the file if Which is 0, and otherwise the form
   pragma Export (Ada, Element_File_Text, "_psc_host_element_file_text");

   procedure Element_File_Text
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      F : Element_File_Ptr;
   begin
      F := File (Fetch_Word (Params, 1));
      Return_Text
        (Params,
         (if Fetch_Word (Params, 2) = 0 then SIO.Name (F.File)
          else SIO.Form (F.File)));
   exception
      when E : others =>
         Return_Text (Params, "", Status_Of (E));
   end Element_File_Text;

   -------------------
   -- Write_Element --
   -------------------

   procedure Write_Element
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Write_Component_To_Host (File : Integer; Item : Component_Type;
   --    Like : Array_Type) return Integer
   pragma Export (Ada, Write_Element, "_psc_host_write_element");

   procedure Write_Element
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Image : Unbounded_String;
   begin
      GNAT.Task_Lock.Lock;
      declare
         F : constant Element_File_Ptr := File (Fetch_Word (Params, 1));
      begin
         if F.Mode = In_File then
            raise Mode_Error;
         end if;
         Encode
           (Fetch_Word (Params, 2), Basic_Array_Comp_Type (Static_Link),
            Image);
         while F.Elements.Last_Index < F.Next loop
            --  There might be a gap in a direct file
            F.Elements.Append ("");
         end loop;
         F.Elements.Replace_Element (F.Next, To_String (Image));
         F.Next := F.Next + 1;
         F.Is_Changed := True;
      end;
      GNAT.Task_Lock.Unlock;
      Store_Word (Params, 0, 0);
   exception
      when E : others =>
         GNAT.Task_Lock.Unlock;
         Return_Error (Params, Status_Of (E));
   end Write_Element;

   ------------------
   -- Read_Element --
   ------------------

   procedure Read_Element
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Read_Component_From_Host (File, Index : Integer;
   --    Like : Array_Type) return Component_Type
   --  Return null if what was written is not a value of the type
   pragma Export (Ada, Read_Element, "_psc_host_read_element");

   procedure Read_Element
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Element_Type : constant Non_Op_Map_Type_Ptr :=
        Basic_Array_Comp_Type (Static_Link);
      Target_Rgn   : constant Stg_Rgn_Ptr :=
        (if Is_Small (Element_Type) then null
         else Stg_Rgn_Of_Large_Obj (Fetch_Word (Params, 0)));
      Position     : Positive := 1;
      Value        : Word_Type;
   begin
      GNAT.Task_Lock.Lock;
      declare
         Image : constant String := File (Fetch_Word (Params, 1)).Elements
           (Integer (Fetch_Word (Params, 2)));
      begin
         Decode
           (Image, Position, Element_Type, Target_Rgn, Context.Server_Index,
            Value);
         if Position /= Image'Last + 1 then
            raise Data_Error;
         end if;
      end;
      GNAT.Task_Lock.Unlock;
      Store_Word (Params, 0, Value);
   exception
      when others =>
         GNAT.Task_Lock.Unlock;
         Store_Word
           (Params, 0, Null_For_Type_Or_Stg_Rgn (Element_Type, Target_Rgn));
   end Read_Element;

   use PSC.Strings;
begin
   Builtins.Register_Builtin
     (String_Lookup ("#host_open_element_file"), Open_Element_File'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#host_element_file_operation"),
      Element_File_Operation'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#host_element_file_text"), Element_File_Text'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#host_write_element"), Write_Element'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#host_read_element"), Read_Element'Access);
end PSC.Interpreter.Element_IO;
