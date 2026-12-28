--  Ada.Streams (RM 13.13.1)

package Ada.Streams
  with Nonblocking => False
is
   pragma Pure;

   type Root_Stream_Type is abstract tagged limited private;

   type Stream_Element is mod 2 ** 8;

   type Stream_Element_Offset is range -(2 ** 62) .. 2 ** 62 - 1;

   subtype Stream_Element_Count is
     Stream_Element_Offset range 0 .. Stream_Element_Offset'Last;

   type Stream_Element_Array is
     array (Stream_Element_Offset range <>) of aliased Stream_Element;

   procedure Read
     (Stream : in out Root_Stream_Type;
      Item   : out Stream_Element_Array;
      Last   : out Stream_Element_Offset) is abstract;

   procedure Write
     (Stream : in out Root_Stream_Type;
      Item   : in Stream_Element_Array) is abstract;

   --  The rest is used by the stream-oriented attributes.  See
   --  interpreter/psc-interpreter-streams.adb.

   procedure A2X_Put_Bytes
     (Stream : in out Root_Stream_Type; Buffer, Count : Integer);
   procedure A2X_Get_Bytes
     (Stream : in out Root_Stream_Type; Buffer, Count : Integer);
   --  Write or read the first Count bytes of the buffer

   procedure A2X_Put_Tag (Stream : in out Root_Stream_Type; Index : Integer);
   function A2X_Get_Tag
     (Stream : in out Root_Stream_Type; Ancestor : Integer) return Integer;
   --  Write or read the external tag of a type, which is given by the index
   --  of its type descriptor

private
   type Root_Stream_Type is abstract tagged limited null record;
end Ada.Streams;
