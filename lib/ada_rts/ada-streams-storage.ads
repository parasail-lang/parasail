--  Ada.Streams.Storage (RM 13.13.1)

package Ada.Streams.Storage
  with Pure, Nonblocking
is
   type Storage_Stream_Type is abstract new Root_Stream_Type with private;

   function Element_Count (Stream : Storage_Stream_Type)
     return Stream_Element_Count is abstract;

   procedure Clear (Stream : in out Storage_Stream_Type) is abstract;

private
   type Storage_Stream_Type is
     abstract new Root_Stream_Type with null record;
end Ada.Streams.Storage;
