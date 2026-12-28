with Ada.Assertions; use Ada.Assertions;
with Ada.Streams; use Ada.Streams;
with Ada.Text_IO; use Ada.Text_IO;
procedure Constants_And_Streams is
   --  Checks after a deferred constant, T'Read and T'Input
   package Buffers is
      type Buffer is new Root_Stream_Type with record
         Data : Stream_Element_Array (1 .. 200);
         First, Last : Stream_Element_Offset := 0;
      end record;
      overriding procedure Read
        (Stream : in out Buffer; Item : out Stream_Element_Array;
         Last : out Stream_Element_Offset);
      overriding procedure Write
        (Stream : in out Buffer; Item : Stream_Element_Array);
   end Buffers;
   package body Buffers is
      overriding procedure Read
        (Stream : in out Buffer; Item : out Stream_Element_Array;
         Last : out Stream_Element_Offset) is
      begin
         Last := Item'First - 1;
         while Last < Item'Last and then Stream.First < Stream.Last loop
            Last := Last + 1;
            Stream.First := Stream.First + 1;
            Item (Last) := Stream.Data (Stream.First);
         end loop;
      end Read;
      overriding procedure Write
        (Stream : in out Buffer; Item : Stream_Element_Array) is
      begin
         for E of Item loop
            Stream.Last := Stream.Last + 1;
            Stream.Data (Stream.Last) := E;
         end loop;
      end Write;
   end Buffers;

   generic
      Low : Integer;
   package Limits is
      type Limit is private with Type_Invariant => Value (Limit) >= 0;
      function Value (L : Limit) return Integer;
      type Pair is record A, B : Limit; end record;
      Minimum : constant Limit;
      Both : constant Pair;
   private
      type Limit is new Integer;
      function Value (L : Limit) return Integer is (Integer (L));
      Hidden : constant Limit := -7;     --  No check
      Minimum : constant Limit := Limit (abs Low);
      Both : constant Pair := (1, Limit'Base (Low));
   end Limits;
   package Good is new Limits (0);
   use Good;
   S : aliased Buffers.Buffer;
   L : Limit := Minimum;
   P : Pair := Both;
begin
   Put_Line (Value (L)'Image & Value (P.B)'Image);
   begin
      declare
         package Bad is new Limits (-1);
      begin
         Put_Line ("no check of the constant");
      end;
   exception
      when Assertion_Error => Put_Line ("constant: exception");
   end;
   for I in Integer range -1 .. 1 loop
      Integer'Write (S'Access, I);
      Integer'Write (S'Access, I);
      Integer'Write (S'Access, 1);
      Integer'Write (S'Access, I);
      begin
         Limit'Read (S'Access, L);
         Put_Line ("Read" & Value (L)'Image);
      exception
         when Assertion_Error => Put_Line ("Read: exception");
      end;
      begin
         L := Limit'Input (S'Access);
         Put_Line ("Input" & Value (L)'Image);
      exception
         when Assertion_Error => Put_Line ("Input: exception");
      end;
      begin
         Pair'Read (S'Access, P);
         Put_Line ("Pair" & Value (P.B)'Image);
      exception
         when Assertion_Error => Put_Line ("Pair: exception");
      end;
   end loop;
end Constants_And_Streams;
