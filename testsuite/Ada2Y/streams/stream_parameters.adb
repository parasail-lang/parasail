with Ada.Streams; use Ada.Streams;
with Ada.Text_IO; use Ada.Text_IO;
--  Read and Write of a stream type with a discriminant, called by the
--  implementation of the attributes
procedure Stream_Parameters is
   package Streams is
      type Store (Size : Stream_Element_Count) is new Root_Stream_Type with
      record
         First    : Stream_Element_Offset := 1;
         Last     : Stream_Element_Count := 0;
         Contents : Stream_Element_Array (1 .. Size);
      end record;

      overriding procedure Read
        (Stream : in out Store; Item : out Stream_Element_Array;
         Last : out Stream_Element_Offset);
      overriding procedure Write
        (Stream : in out Store; Item : in Stream_Element_Array);
   end Streams;

   package body Streams is
      overriding procedure Read
        (Stream : in out Store; Item : out Stream_Element_Array;
         Last : out Stream_Element_Offset) is
      begin
         if not Stream'Constrained then
            Put_Line ("not constrained");
         end if;
         if Item'Length > Stream.Last - Stream.First + 1 then
            Last := Item'First - 1;
            return;
         end if;
         Item := Stream.Contents
           (Stream.First .. Stream.First + Item'Length - 1);
         Stream.First := Stream.First + Item'Length;
         Last := Item'Last;
      end Read;

      overriding procedure Write
        (Stream : in out Store; Item : in Stream_Element_Array) is
      begin
         Stream.Contents (Stream.Last + 1 .. Stream.Last + Item'Length) :=
           Item;
         Stream.Last := Stream.Last + Item'Length;
      end Write;
   end Streams;

   S : aliased Streams.Store (200);
begin
   Integer'Write (S'Access, 42);
   String'Output (S'Access, "hello");
   Put_Line (Integer'Input (S'Access)'Image);
   Put_Line (String'Input (S'Access));
   Put_Line (Boolean'Image (S.First = S.Last + 1));
end Stream_Parameters;
