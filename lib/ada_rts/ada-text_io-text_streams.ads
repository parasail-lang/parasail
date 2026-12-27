--  Ada.Text_IO.Text_Streams (RM A.12.2)

with Ada.Streams;
package Ada.Text_IO.Text_Streams
  with Global => in out synchronized
is

   type Stream_Access is access all Streams.Root_Stream_Type'Class;

   function Stream (File : in File_Type) return Stream_Access;

private
   type Text_Stream is new Streams.Root_Stream_Type with record
      Number : Integer := 0;
      --  That of the file
   end record;

   overriding procedure Read
     (Stream : in out Text_Stream;
      Item   : out Streams.Stream_Element_Array;
      Last   : out Streams.Stream_Element_Offset);
   overriding procedure Write
     (Stream : in out Text_Stream; Item : in Streams.Stream_Element_Array);
end Ada.Text_IO.Text_Streams;
