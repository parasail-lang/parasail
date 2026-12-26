--  A stream that is kept in memory
with Ada.Streams; use Ada.Streams;
package Memory_Streams is
   type Memory_Stream (Size : Stream_Element_Count) is new Root_Stream_Type with
      record
         First : Stream_Element_Offset := 1;
         Last  : Stream_Element_Offset := 0;
         Data  : Stream_Element_Array (1 .. Size);
      end record;
   procedure Read
     (Stream : in out Memory_Stream; Item : out Stream_Element_Array;
      Last : out Stream_Element_Offset);
   procedure Write
     (Stream : in out Memory_Stream; Item : in Stream_Element_Array);
   function Used (Stream : Memory_Stream) return Integer;
end Memory_Streams;
