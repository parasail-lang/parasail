--  A user-defined attribute of a scalar type

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Streams; use Ada.Streams;
with Memory_Streams; use Memory_Streams;
procedure Scalar_Op is
   type Int is range 1 .. 1000;
   procedure Rd (Stream : access Root_Stream_Type'Class; Item : out Int'Base);
   procedure Wr (Stream : access Root_Stream_Type'Class; Item : Int'Base);
   for Int'Read use Rd;
   for Int'Write use Wr;
   procedure Rd (Stream : access Root_Stream_Type'Class; Item : out Int'Base) is
   begin
      Integer'Read (Stream, Integer (Item));
      Put_Line ("Rd");
   end Rd;
   procedure Wr (Stream : access Root_Stream_Type'Class; Item : Int'Base) is
   begin
      Integer'Write (Stream, Integer (Item));
      Put_Line ("Wr");
   end Wr;
   S : aliased Memory_Stream (1000);
   X : Int;
begin
   Int'Write (S'Access, 5);
   Int'Read (S'Access, X);
   Put_Line (X'Image);
end Scalar_Op;
