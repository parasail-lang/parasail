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

with Ada.Calendar.Arithmetic;
with Ada.Calendar.Formatting;
with Ada.Calendar.Time_Zones;
with Ada.Characters.Conversions;
with Ada.Characters.Handling;  use Ada.Characters.Handling;
with Ada.Command_Line;
with Ada.Containers.Vectors;
with Ada.Directories.Hierarchical_File_Names;
with Ada.Environment_Variables;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;              use Ada.Text_IO;
with GNAT.Task_Lock;
with Interfaces;

with PSC.Interpreter.Builtins;
with PSC.Strings;
with PSC.Univ_Strings;
pragma Elaborate (PSC.Interpreter.Builtins);
pragma Elaborate (PSC.Strings);
pragma Elaborate (Ada.Text_IO);

package body PSC.Interpreter.Host_IO is

   type File_Ptr is access File_Type;

   package File_Vectors is new Ada.Containers.Vectors (Positive, File_Ptr);
   Files : File_Vectors.Vector;
   --  The files with numbers above Last_Standard.  A closed file's number is
   --  used again.

   Last_Standard : constant := 3;
   --  File numbers 1, 2 and 3 are standard input, output and error.

   Current_In  : Word_Type := 1;
   Current_Out : Word_Type := 2;
   Current_Err : Word_Type := 3;

   function Opened_File (Number : Word_Type) return File_Ptr;
   --  Return the file with the given number, which is not a standard file.
   --  Raise Status_Error if there is none.

   function Opened_File (Number : Word_Type) return File_Ptr is
   begin
      if Number > Last_Standard
        and then Integer (Number) <= Files.Last_Index + Last_Standard
      then
         return Files (Integer (Number) - Last_Standard);
      end if;
      raise Status_Error;
   end Opened_File;

   function File (Number : Word_Type) return File_Access is
     (case Number is
         when 1 => Standard_Input,
         when 2 => Standard_Output,
         when 3 => Standard_Error,
         when others => Opened_File (Number).all'Unchecked_Access);
   --  Return any file

   function Text_Stream (Number : Word_Type)
     return Ada.Text_IO.Text_Streams.Stream_Access is
     (Ada.Text_IO.Text_Streams.Stream (File (Number).all));

   function New_File return Word_Type;
   --  Return the number of a file that is not in use

   function New_File return Word_Type is
   begin
      for I in 1 .. Files.Last_Index loop
         if not Is_Open (Files (I).all) then
            return Word_Type (I + Last_Standard);
         end if;
      end loop;
      Files.Append (new File_Type);
      return Word_Type (Files.Last_Index + Last_Standard);
   end New_File;

   function Status_Of (Excep : Ada.Exceptions.Exception_Occurrence)
     return Status_Code is
      use Ada.Exceptions;
      Id : constant Exception_Id := Exception_Identity (Excep);
   begin
      if Id = Status_Error'Identity then
         return Status_Err;
      elsif Id = Mode_Error'Identity then
         return Mode_Err;
      elsif Id = Name_Error'Identity then
         return Name_Err;
      elsif Id = Use_Error'Identity then
         return Use_Err;
      elsif Id = Device_Error'Identity then
         return Device_Err;
      elsif Id = End_Error'Identity then
         return End_Err;
      elsif Id = Data_Error'Identity then
         return Data_Err;
      elsif Id = Layout_Error'Identity then
         return Layout_Err;
      end if;
      Reraise_Occurrence (Excep);
      return OK;
   end Status_Of;

   function Text_Param (Params : Word_Ptr; Index : Offset_Within_Area)
     return String is
     (Ada.Characters.Conversions.To_String
        (Wide_Wide_String'
           (Univ_Strings.To_Wide_Wide_String
              (Univ_Strings.From_Word_Type (Fetch_Word (Params, Index)))),
         Substitute => '?'));

   procedure Return_Text
     (Params : Word_Ptr; Text : String; Status : Status_Code := OK) is
   begin
      Store_Word (Params, 0, Univ_Strings.To_Word_Type
        (Univ_Strings.From_Wide_Wide_String
           (Wide_Wide_Character'Val (Status_Code'Pos (Status))
              & Ada.Characters.Conversions.To_Wide_Wide_String (Text),
            Null_For_Rgn => Fetch_Word (Params, 0))));
   end Return_Text;

   procedure Return_Error (Params : Word_Ptr; Status : Status_Code) is
   begin
      Store_Word (Params, 0, -Status_Code'Pos (Status));
   end Return_Error;

   pragma Assertion_Policy (Pre => Ignore);
   --  Text_IO in the library of GNAT has preconditions about the mode of a
   --  file, which would hide its own checks that raise Mode_Error

   package LLI_IO is new Ada.Text_IO.Integer_IO (Long_Long_Integer);
   package U64_IO is new Ada.Text_IO.Modular_IO (Interfaces.Unsigned_64);
   package Real_IO is new Ada.Text_IO.Float_IO (Long_Float);

   function Trimmed (S : String) return String is
     (Ada.Strings.Fixed.Trim (S, Ada.Strings.Both));

   --  The values below must match lib/ada_rts/host_io.ads

   type Number_Kind is (Signed, Modular, Real, Enumeration);

   type File_Operation is
     (Op_Is_Open, Op_Mode, Op_Close, Op_Delete, Op_Reset, Op_Flush,
      Op_Col, Op_Line, Op_Page, Op_Line_Length, Op_Page_Length,
      Op_Set_Col, Op_Set_Line, Op_Set_Line_Length, Op_Set_Page_Length,
      Op_New_Line, Op_New_Page, Op_Skip_Line, Op_Skip_Page,
      Op_End_Of_Line, Op_End_Of_Page, Op_End_Of_File,
      Op_Get, Op_Look_Ahead, Op_Get_Immediate, Op_Get_If_Available,
      Op_Current_Input, Op_Current_Output, Op_Current_Error,
      Op_Set_Input, Op_Set_Output, Op_Set_Error);

   type Text_Operation is
     (Get_Line_Up_To, Get_Whole_Line, Get_Number, Get_Name, Get_Form);

   End_Of_Line_Code : constant := 256;
   --  Returned by Op_Look_Ahead at the end of a line, and by
   --  Op_Get_If_Available if there is no character

   ---------------
   -- Open_File --
   ---------------

   procedure Open_File
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Open_File (Create, Mode : Integer; Name, Form : Univ_String)
   --    return Integer
   --  Open a file, or create one if Create is 1, and return its number
   pragma Export (Ada, Open_File, "_psc_host_open_file");

   procedure Open_File
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Create_It : constant Boolean := Fetch_Word (Params, 1) = 1;
      Mode : constant File_Mode := File_Mode'Val (Fetch_Word (Params, 2));
      Name : constant String := Text_Param (Params, 3);
      Form : constant String := Text_Param (Params, 4);
      Number : Word_Type;
   begin
      GNAT.Task_Lock.Lock;
      Number := New_File;
      if Create_It then
         Create (Opened_File (Number).all, Mode, Name, Form);
      else
         Open (Opened_File (Number).all, Mode, Name, Form);
      end if;
      GNAT.Task_Lock.Unlock;
      Store_Word (Params, 0, Number);
   exception
      when E : others =>
         GNAT.Task_Lock.Unlock;
         Return_Error (Params, Status_Of (E));
   end Open_File;

   -----------------------
   -- Do_File_Operation --
   -----------------------

   procedure Do_File_Operation
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func File_Operation (File, Op, Arg : Integer) return Integer
   pragma Export (Ada, Do_File_Operation, "_psc_host_file_operation");

   procedure Do_File_Operation
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Number : constant Word_Type := Fetch_Word (Params, 1);
      Op : constant File_Operation :=
        File_Operation'Val (Fetch_Word (Params, 2));
      Arg : constant Word_Type := Fetch_Word (Params, 3);
      Result : Word_Type := 0;
      Must_Lock : constant Boolean :=
        Op not in Op_Skip_Line .. Op_Get_If_Available;
      --  Reading might take forever

      function The_File return File_Access is (File (Number));

      function Number_Of (B : Boolean) return Word_Type is
        (Boolean'Pos (B));

      function Is_In_Use (Number : Word_Type) return Boolean is
      begin
         return Is_Open (File (Number).all);
      exception
         when Status_Error =>
            return False;
      end Is_In_Use;

      function To_Count (Value : Word_Type) return Count is
      begin
         if Value < 0 or else Value > Word_Type (Count'Last) then
            raise Layout_Error;
         end if;
         return Count (Value);
      end To_Count;

      Ch : Character;
      Flag : Boolean;
   begin
      if Must_Lock then
         GNAT.Task_Lock.Lock;
      end if;

      case Op is
         when Op_Is_Open =>
            Result := Number_Of (Is_In_Use (Number));
         when Op_Mode =>
            Result := File_Mode'Pos (Mode (The_File.all));
         when Op_Close =>
            Close (Opened_File (Number).all);
         when Op_Delete =>
            Delete (Opened_File (Number).all);
         when Op_Reset =>
            if Arg < 0 then
               Reset (Opened_File (Number).all);
            else
               Reset (Opened_File (Number).all, File_Mode'Val (Arg));
            end if;
         when Op_Flush =>
            Flush (The_File.all);
         when Op_Col =>
            Result := Word_Type (Col (The_File.all));
         when Op_Line =>
            Result := Word_Type (Line (The_File.all));
         when Op_Page =>
            Result := Word_Type (Page (The_File.all));
         when Op_Line_Length =>
            Result := Word_Type (Line_Length (The_File.all));
         when Op_Page_Length =>
            Result := Word_Type (Page_Length (The_File.all));
         when Op_Set_Col =>
            Set_Col (The_File.all, To_Count (Arg));
         when Op_Set_Line =>
            Set_Line (The_File.all, To_Count (Arg));
         when Op_Set_Line_Length =>
            Set_Line_Length (The_File.all, To_Count (Arg));
         when Op_Set_Page_Length =>
            Set_Page_Length (The_File.all, To_Count (Arg));
         when Op_New_Line =>
            New_Line (The_File.all, To_Count (Arg));
         when Op_New_Page =>
            New_Page (The_File.all);
         when Op_Skip_Line =>
            Skip_Line (The_File.all, To_Count (Arg));
         when Op_Skip_Page =>
            Skip_Page (The_File.all);
         when Op_End_Of_Line =>
            Result := Number_Of (End_Of_Line (The_File.all));
         when Op_End_Of_Page =>
            Result := Number_Of (End_Of_Page (The_File.all));
         when Op_End_Of_File =>
            Result := Number_Of (End_Of_File (The_File.all));
         when Op_Get =>
            Get (The_File.all, Ch);
            Result := Character'Pos (Ch);
         when Op_Look_Ahead =>
            Look_Ahead (The_File.all, Ch, Flag);
            Result :=
              (if Flag then End_Of_Line_Code else Character'Pos (Ch));
         when Op_Get_Immediate =>
            Get_Immediate (The_File.all, Ch);
            Result := Character'Pos (Ch);
         when Op_Get_If_Available =>
            Get_Immediate (The_File.all, Ch, Flag);
            Result :=
              (if Flag then Character'Pos (Ch) else End_Of_Line_Code);
         when Op_Current_Input =>
            Result := Current_In;
         when Op_Current_Output =>
            Result := Current_Out;
         when Op_Current_Error =>
            Result := Current_Err;
         when Op_Set_Input =>
            Set_Input (The_File.all);
            Current_In := Number;
         when Op_Set_Output =>
            Set_Output (The_File.all);
            Current_Out := Number;
         when Op_Set_Error =>
            Set_Error (The_File.all);
            Current_Err := Number;
      end case;

      if Must_Lock then
         GNAT.Task_Lock.Unlock;
      end if;
      Store_Word (Params, 0, Result);
   exception
      when E : others =>
         if Must_Lock then
            GNAT.Task_Lock.Unlock;
         end if;
         Return_Error (Params, Status_Of (E));
   end Do_File_Operation;

   --------------
   -- Put_Text --
   --------------

   procedure Put_Text
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Put_Text (File : Integer; Item : Univ_String;
   --    How : Integer) return Integer
   --  How is 0 for an ordinary Put, 1 for Put_Line, and 2 for the image of a
   --  number or enumeration literal, which must fit on one line
   pragma Export (Ada, Put_Text, "_psc_host_put_text");

   procedure Put_Text
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Item : constant String := Text_Param (Params, 2);
      How  : constant Word_Type := Fetch_Word (Params, 3);
   begin
      GNAT.Task_Lock.Lock;
      declare
         F : constant File_Access := File (Fetch_Word (Params, 1));
      begin
         if How = 1 then
            Put_Line (F.all, Item);
         else
            if How = 2 and then Line_Length (F.all) /= 0 then
               if Item'Length > Line_Length (F.all) then
                  raise Layout_Error;
               elsif Col (F.all) + Item'Length - 1 > Line_Length (F.all) then
                  New_Line (F.all);
               end if;
            end if;
            Put (F.all, Item);
         end if;
      end;
      GNAT.Task_Lock.Unlock;
      Store_Word (Params, 0, 0);
   exception
      when E : others =>
         GNAT.Task_Lock.Unlock;
         Return_Error (Params, Status_Of (E));
   end Put_Text;

   function Literal_In (Text : String; Last : out Natural) return String;
   --  Return the identifier or character literal that follows any blanks at
   --  the start of Text, and set Last to the index of its last character

   function Literal_In (Text : String; Last : out Natural) return String is
      First : Positive := Text'First;
   begin
      while First <= Text'Last
        and then (Text (First) = ' ' or else Text (First) = ASCII.HT)
      loop
         First := First + 1;
      end loop;
      if First > Text'Last then
         raise End_Error;
      elsif Text (First) = ''' then
         if First + 2 <= Text'Last and then Text (First + 2) = ''' then
            Last := First + 2;
            return Text (First .. Last);
         end if;
      elsif Is_Letter (Text (First)) then
         Last := First;
         while Last < Text'Last
           and then (Is_Alphanumeric (Text (Last + 1))
                      or else (Text (Last + 1) = '_'
                                and then Text (Last) /= '_'))
         loop
            Last := Last + 1;
         end loop;
         return Text (First .. Last);
      end if;
      raise Data_Error;
   end Literal_In;

   function Get_Literal (F : File_Type) return String;
   --  Read an identifier or character literal

   function Get_Literal (F : File_Type) return String is
      Result : String (1 .. 1024);
      Len : Natural := 0;
      Ch : Character;
      At_End : Boolean;

      procedure Take;
      --  Add the next character to Result

      procedure Take is
      begin
         Get (F, Ch);
         if Len = Result'Last then
            raise Data_Error;
         end if;
         Len := Len + 1;
         Result (Len) := Ch;
      end Take;
   begin
      loop
         Look_Ahead (F, Ch, At_End);
         if At_End then
            Skip_Line (F);
         else
            exit when Ch /= ' ' and then Ch /= ASCII.HT;
            Get (F, Ch);
         end if;
      end loop;
      if Ch = ''' then
         for I in 1 .. 3 loop
            Look_Ahead (F, Ch, At_End);
            exit when At_End or else (I = 3 and then Ch /= ''');
            Take;
         end loop;
      elsif Is_Letter (Ch) then
         loop
            Take;
            Look_Ahead (F, Ch, At_End);
            exit when At_End
              or else not
                (Is_Alphanumeric (Ch)
                  or else (Ch = '_' and then Result (Len) /= '_'));
         end loop;
      else
         raise Data_Error;
      end if;
      return Result (1 .. Len);
   end Get_Literal;

   --------------
   -- Get_Text --
   --------------

   procedure Get_Text
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Get_Text (File, Op, Kind, Arg : Integer) return Univ_String
   --  Arg is the maximum length for Get_Line_Up_To, or the width for
   --  Get_Number.  Kind is the kind of number (or literal).
   pragma Export (Ada, Get_Text, "_psc_host_get_text");

   procedure Get_Text
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Op   : constant Text_Operation :=
        Text_Operation'Val (Fetch_Word (Params, 2));
      Kind : constant Number_Kind :=
        Number_Kind'Val (Fetch_Word (Params, 3));
      Arg  : constant Natural := Natural (Fetch_Word (Params, 4));
      F    : File_Access;
   begin
      F := File (Fetch_Word (Params, 1));
      case Op is
         when Get_Line_Up_To =>
            declare
               Buffer : String (1 .. Arg);
               Last : Natural;
            begin
               Get_Line (F.all, Buffer, Last);
               Return_Text (Params, Buffer (1 .. Last));
            end;
         when Get_Whole_Line =>
            Return_Text (Params, Get_Line (F.all));
         when Get_Number =>
            case Kind is
               when Signed =>
                  declare
                     Item : Long_Long_Integer;
                  begin
                     LLI_IO.Get (F.all, Item, Arg);
                     Return_Text (Params, Trimmed (Item'Image));
                  end;
               when Modular =>
                  declare
                     Item : Interfaces.Unsigned_64;
                  begin
                     U64_IO.Get (F.all, Item, Arg);
                     Return_Text (Params, Trimmed (Item'Image));
                  end;
               when Real =>
                  declare
                     Item : Long_Float;
                  begin
                     Real_IO.Get (F.all, Item, Arg);
                     Return_Text (Params, Trimmed (Item'Image));
                  end;
               when Enumeration =>
                  Return_Text (Params, Get_Literal (F.all));
            end case;
         when Get_Name =>
            Return_Text (Params, Name (F.all));
         when Get_Form =>
            Return_Text (Params, Form (F.all));
      end case;
   exception
      when E : others =>
         Return_Text (Params, "", Status_Of (E));
   end Get_Text;

   -----------------
   -- Scan_Number --
   -----------------

   procedure Scan_Number
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Scan_Number (Kind : Integer; From : Univ_String)
   --    return Univ_String
   --  Return the number of characters of From used, a blank, and the image
   --  of the number (or literal) at the start of From
   pragma Export (Ada, Scan_Number, "_psc_host_scan_number");

   procedure Scan_Number
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Kind : constant Number_Kind :=
        Number_Kind'Val (Fetch_Word (Params, 1));
      From : constant String := Text_Param (Params, 2);
      Last : Natural := 0;

      procedure Return_Image (Image : String);

      procedure Return_Image (Image : String) is
      begin
         Return_Text (Params, Trimmed (Last'Image) & ' ' & Trimmed (Image));
      end Return_Image;
   begin
      case Kind is
         when Signed =>
            declare
               Item : Long_Long_Integer;
            begin
               LLI_IO.Get (From, Item, Last);
               Return_Image (Item'Image);
            end;
         when Modular =>
            declare
               Item : Interfaces.Unsigned_64;
            begin
               U64_IO.Get (From, Item, Last);
               Return_Image (Item'Image);
            end;
         when Real =>
            declare
               Item : Long_Float;
            begin
               Real_IO.Get (From, Item, Last);
               Return_Image (Item'Image);
            end;
         when Enumeration =>
            declare
               Literal : constant String := Literal_In (From, Last);
            begin
               Return_Image (Literal);
            end;
      end case;
   exception
      when E : others =>
         Return_Text (Params, "", Status_Of (E));
   end Scan_Number;

   -------------------
   -- Integer_Image --
   -------------------

   procedure Integer_Image
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Integer_Image (Item, Kind, Base : Integer) return Univ_String
   pragma Export (Ada, Integer_Image, "_psc_host_integer_image");

   procedure Integer_Image
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Item : constant Word_Type := Fetch_Word (Params, 1);
      Base : constant Number_Base := Number_Base (Fetch_Word (Params, 3));
      Buffer : String (1 .. 80);
   begin
      if Number_Kind'Val (Fetch_Word (Params, 2)) = Modular then
         U64_IO.Put
           (Buffer, Interfaces.Unsigned_64 (To_Unsigned_Word (Item)), Base);
      else
         LLI_IO.Put (Buffer, Long_Long_Integer (Item), Base);
      end if;
      Return_Text (Params, Trimmed (Buffer));
   exception
      when E : others =>
         Return_Text (Params, "", Status_Of (E));
   end Integer_Image;

   ----------------
   -- Real_Image --
   ----------------

   procedure Real_Image
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Real_Image (Item : Univ_Real; Fore, Aft, Exp : Integer)
   --    return Univ_String
   pragma Export (Ada, Real_Image, "_psc_host_real_image");

   procedure Real_Image
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Buffer : String (1 .. 1024);
   begin
      Real_IO.Put
        (Buffer, Long_Float (To_Univ_Real (Fetch_Word (Params, 1))),
         Aft => Field (Fetch_Word (Params, 3)),
         Exp => Field (Fetch_Word (Params, 4)));
      declare
         Image : constant String := Trimmed (Buffer);
         Num_Before_Point : constant Natural :=
           Ada.Strings.Fixed.Index (Image, ".") - 1;
         Fore : constant Natural := Natural (Fetch_Word (Params, 2));
         use Ada.Strings.Fixed;
      begin
         Return_Text
           (Params,
            (if Num_Before_Point < Fore
             then (Fore - Num_Before_Point) * ' ' else "") & Image);
      end;
   exception
      when E : others =>
         Return_Text (Params, "", Status_Of (E));
   end Real_Image;

   procedure Plain_Real_Image
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   pragma Export (Ada, Plain_Real_Image, "_psc_real_image");
   --  func Real_Image (Item : Univ_Real; Fore, Aft, Exp : Univ_Integer)
   --    return Univ_String
   --  Like Real_Image, but with no status

   procedure Plain_Real_Image
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Buffer : String (1 .. 1024);
   begin
      Real_IO.Put
        (Buffer, Long_Float (To_Univ_Real (Fetch_Word (Params, 1))),
         Aft => Field (Fetch_Word (Params, 3)),
         Exp => Field (Fetch_Word (Params, 4)));
      Store_Word (Params, 0, Univ_Strings.To_Word_Type
        (Univ_Strings.From_String (Trimmed (Buffer),
           Null_For_Rgn => Fetch_Word (Params, 0))));
   end Plain_Real_Image;

   ---------------
   -- UTC_Clock --
   ---------------

   Start_Of_2150 : constant Ada.Calendar.Time :=
     Ada.Calendar.Formatting.Time_Of (2150, 1, 1, 0, 0, 0);
   --  In UTC

   function To_Nanos (Date : Ada.Calendar.Time) return Word_Type is
      use Ada.Calendar.Arithmetic;
      Days    : Day_Count;
      Seconds : Duration;
      Leap    : Leap_Seconds_Count;
   begin
      Difference (Date, Start_Of_2150, Days, Seconds, Leap);
      return Word_Type
        (Long_Long_Integer (Days) * 86_400_000_000_000
         + Long_Long_Integer (Long_Long_Float (Seconds) * 1.0E9));
   end To_Nanos;

   procedure UTC_Clock
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func UTC_Clock () return Integer
   pragma Export (Ada, UTC_Clock, "_psc_host_utc_clock");

   procedure UTC_Clock
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
   begin
      Store_Word (Params, 0, To_Nanos (Ada.Calendar.Clock));
   end UTC_Clock;

   procedure UTC_Offset
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func UTC_Offset (Nanos : Integer) return Integer
   --  Return the number of minutes that the local time is ahead of UTC at a
   --  given time, or 99_999 if that is not known.
   pragma Export (Ada, UTC_Offset, "_psc_host_utc_offset");

   procedure UTC_Offset
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      use Ada.Calendar, Ada.Calendar.Arithmetic;
      Nanos_Per_Day : constant := 86_400_000_000_000;
      Nanos : constant Word_Type := Fetch_Word (Params, 1);
      Days  : constant Long_Long_Integer := Long_Long_Integer'Max
        (-90_000, Long_Long_Integer'Min
           (91_000, Long_Long_Integer (Nanos) / Nanos_Per_Day));
      --  Not too close to the first and the last day that Time can represent
      Date  : constant Time := Start_Of_2150 + Day_Count (Days)
        + Duration
            ((Long_Long_Integer (Nanos) rem Nanos_Per_Day) / 1_000_000_000);
   begin
      Store_Word
        (Params, 0, Word_Type (Time_Zones.UTC_Time_Offset (Date)));
   exception
      when others =>
         Store_Word (Params, 0, 99_999);
   end UTC_Offset;

   -----------------
   -- Set_Command --
   -----------------

   type Word_Array_Ptr is access Strings.U_String_Array;
   Command : Word_Array_Ptr;
   --  The name of the program and its arguments, or null

   procedure Set_Command (Words : Strings.U_String_Array) is
   begin
      Command := new Strings.U_String_Array'(Words);
      --  Not worth releasing
   end Set_Command;

   --------------------
   -- Argument_Count --
   --------------------

   procedure Argument_Count
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Argument_Count () return Integer
   pragma Export (Ada, Argument_Count, "_psc_host_argument_count");

   procedure Argument_Count
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr) is
   begin
      Store_Word
        (Params, 0,
         Word_Type
           (if Command = null then Ada.Command_Line.Argument_Count
            else Command'Length - 1));
   end Argument_Count;

   --------------
   -- Argument --
   --------------

   procedure Argument
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Argument (Number : Integer) return Univ_String
   --  Return the argument with the given number, or the name of the program
   --  if it is 0.  The number must not be too large.
   pragma Export (Ada, Argument, "_psc_host_argument");

   procedure Argument
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Number : constant Natural := Natural (Fetch_Word (Params, 1));
   begin
      Return_Text
        (Params,
         (if Command /= null
          then Strings.To_String (Command (Command'First + Number))
          elsif Number = 0 then Ada.Command_Line.Command_Name
          else Ada.Command_Line.Argument (Number)));
   end Argument;

   -----------------
   -- Environment --
   -----------------

   procedure Environment
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Environment (Op : Integer; Name, Value : Univ_String)
   --    return Univ_String
   --  See Host_IO in lib/ada_rts
   pragma Export (Ada, Environment, "_psc_host_environment");

   procedure Environment
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      package Env renames Ada.Environment_Variables;
      type Env_Operation is (Get_Value, Set, Clear, Clear_All, Get_All);
      Op    : constant Env_Operation :=
        Env_Operation'Val (Fetch_Word (Params, 1));
      Name  : constant String := Text_Param (Params, 2);
      Value : constant String := Text_Param (Params, 3);
      All_Variables : Ada.Strings.Unbounded.Unbounded_String;

      procedure Add (Name, Value : String) is
      begin
         Ada.Strings.Unbounded.Append
           (All_Variables, Name & '=' & Value & ASCII.NUL);
      end Add;
   begin
      GNAT.Task_Lock.Lock;
      case Op is
         when Get_Value =>
            Return_Text
              (Params, (if Env.Exists (Name) then '1' & Env.Value (Name)
                        else "0"));
         when Set =>
            if Name = "" or else (for some C of Name => C = '=') then
               Return_Text (Params, "0");
            else
               Env.Set (Name, Value);
               Return_Text (Params, "1");
            end if;
         when Clear =>
            Env.Clear (Name);
            Return_Text (Params, "1");
         when Clear_All =>
            Env.Clear;
            Return_Text (Params, "1");
         when Get_All =>
            Env.Iterate (Add'Access);
            Return_Text
              (Params,
               '1' & Ada.Strings.Unbounded.To_String (All_Variables));
      end case;
      GNAT.Task_Lock.Unlock;
   exception
      when others =>
         Return_Text (Params, "0");
         GNAT.Task_Lock.Unlock;
   end Environment;

   --------------------
   -- Directory_Text --
   --------------------

   type Directory_Operation is
     (Current_Directory, Set_Directory, Create_Directory, Delete_Directory,
      Create_Path, Delete_Tree, Delete_File, Rename, Copy_File, Full_Name,
      Simple_Name, Containing_Directory, Extension, Base_Name, Compose,
      Name_Case_Equivalence, Exists, Kind, Size, Modification_Time, Search,
      Is_Simple_Name, Is_Root_Directory_Name, Is_Parent_Directory_Name,
      Is_Current_Directory_Name, Is_Full_Name, Is_Relative_Name,
      Initial_Directory, Relative_Name, Compose_Relative);
   --  The positions must match the constants in lib/ada_rts/host_io.ads

   procedure Directory_Text
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Directory_Text (Op : Integer; Name, Other, Form : Univ_String)
   --    return Univ_String
   --  Perform an operation of Ada.Directories, or of its child
   --  Hierarchical_File_Names.  A Boolean result is "0" or "1", an
   --  enumeration literal is a digit, and a number is an image.  If there is
   --  an error, the text after the status is its message.
   pragma Export (Ada, Directory_Text, "_psc_host_directory_text");

   procedure Directory_Text
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      use Ada.Directories;
      package Names renames Ada.Directories.Hierarchical_File_Names;
      package Unb renames Ada.Strings.Unbounded;

      Op    : constant Directory_Operation :=
        Directory_Operation'Val (Fetch_Word (Params, 1));
      Name  : constant String := Text_Param (Params, 2);
      Other : constant String := Text_Param (Params, 3);
      Form  : constant String := Text_Param (Params, 4);

      function Digit (Pos : Natural) return String is
        ((1 => Character'Val (Character'Pos ('0') + Pos)));
      function Digit (B : Boolean) return String is
        (Digit (Boolean'Pos (B)));
      function Digit (K : File_Kind) return String is
        (Digit (File_Kind'Pos (K)));

      function Done return String is ("");

      function Entries_In (Directory, Pattern : String) return String;
      --  Return the entries that match Pattern and the filter, for which
      --  Form has a digit for each File_Kind.  Each entry consists of the
      --  kind, the size, the time, the simple and the full name, each
      --  followed by a null character.

      function Entries_In (Directory, Pattern : String) return String is
         Result : Unb.Unbounded_String;
         Filter : Filter_Type;
         Items  : Search_Type;
         Item   : Directory_Entry_Type;

         procedure Add (Text : String) is
         begin
            Unb.Append (Result, Text & ASCII.NUL);
         end Add;
      begin
         for K in File_Kind loop
            Filter (K) := Form (Form'First + File_Kind'Pos (K)) = '1';
         end loop;
         Start_Search (Items, Directory, Pattern, Filter);
         while More_Entries (Items) loop
            Get_Next_Entry (Items, Item);
            Add (Digit (Kind (Item)));
            Add
              (if Kind (Item) = Ordinary_File then Size (Item)'Image
               else " 0");
            Add (To_Nanos (Modification_Time (Item))'Image);
            Add (Simple_Name (Item));
            Add (Full_Name (Item));
         end loop;
         End_Search (Items);
         return Unb.To_String (Result);
      end Entries_In;

      function Command return String;
      --  Do the operations that are procedures

      function Command return String is
      begin
         case Op is
            when Set_Directory    => Set_Directory (Name);
            when Create_Directory => Create_Directory (Name, Form);
            when Delete_Directory => Delete_Directory (Name);
            when Create_Path      => Create_Path (Name, Form);
            when Delete_Tree      => Delete_Tree (Name);
            when Delete_File      => Delete_File (Name);
            when Rename           => Rename (Name, Other);
            when Copy_File        => Copy_File (Name, Other, Form);
            when others           => raise Program_Error;
         end case;
         return Done;
      end Command;

      function Result return String is
        (case Op is
            when Current_Directory     => Ada.Directories.Current_Directory,
            when Set_Directory .. Copy_File => Command,
            when Full_Name             => Full_Name (Name),
            when Simple_Name           => Simple_Name (Name),
            when Containing_Directory  => Containing_Directory (Name),
            when Extension             => Extension (Name),
            when Base_Name             => Base_Name (Name),
            when Compose               => Compose (Name, Other, Form),
            when Name_Case_Equivalence =>
               Digit (Name_Case_Kind'Pos (Name_Case_Equivalence (Name))),
            when Exists                => Digit (Exists (Name)),
            when Kind                  => Digit (Kind (Name)),
            when Size                  => Size (Name)'Image,
            when Modification_Time     =>
               To_Nanos (Modification_Time (Name))'Image,
            when Search                => Entries_In (Name, Other),
            when Is_Simple_Name        =>
               Digit (Names.Is_Simple_Name (Name)),
            when Is_Root_Directory_Name =>
               Digit (Names.Is_Root_Directory_Name (Name)),
            when Is_Parent_Directory_Name =>
               Digit (Names.Is_Parent_Directory_Name (Name)),
            when Is_Current_Directory_Name =>
               Digit (Names.Is_Current_Directory_Name (Name)),
            when Is_Full_Name          => Digit (Names.Is_Full_Name (Name)),
            when Is_Relative_Name      =>
               Digit (Names.Is_Relative_Name (Name)),
            when Initial_Directory     => Names.Initial_Directory (Name),
            when Relative_Name         => Names.Relative_Name (Name),
            when Compose_Relative      => Names.Compose (Name, Other, Form));
   begin
      GNAT.Task_Lock.Lock;
      Return_Text (Params, Result);
      GNAT.Task_Lock.Unlock;
   exception
      when E : Ada.Text_IO.Status_Error | Ada.Text_IO.Name_Error
         | Ada.Text_IO.Use_Error | Ada.Text_IO.Device_Error =>
         GNAT.Task_Lock.Unlock;
         Return_Text
           (Params, Ada.Exceptions.Exception_Message (E), Status_Of (E));
      when E : others =>
         GNAT.Task_Lock.Unlock;
         Return_Text (Params, Ada.Exceptions.Exception_Message (E), Use_Err);
   end Directory_Text;

   use PSC.Strings;
begin
   Builtins.Register_Builtin
     (String_Lookup ("#host_directory_text"), Directory_Text'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#host_environment"), Environment'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#host_argument_count"), Argument_Count'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#host_argument"), Argument'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#host_utc_clock"), UTC_Clock'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#host_utc_offset"), UTC_Offset'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#host_open_file"), Open_File'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#host_file_operation"), Do_File_Operation'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#host_put_text"), Put_Text'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#host_get_text"), Get_Text'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#host_scan_number"), Scan_Number'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#host_integer_image"), Integer_Image'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#host_real_image"), Real_Image'Access);
   Builtins.Register_Builtin
     (String_Lookup ("#real_image"), Plain_Real_Image'Access);
end PSC.Interpreter.Host_IO;
