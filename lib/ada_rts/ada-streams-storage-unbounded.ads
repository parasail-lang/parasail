--  Ada.Streams.Storage.Unbounded (RM 13.13.1)

private with Ada.Finalization;

package Ada.Streams.Storage.Unbounded
  with Preelaborate, Nonblocking, Global => in out synchronized
is
   type Stream_Type is new Storage_Stream_Type with private
     with Default_Initial_Condition =>
       Element_Count (Stream_Type) = 0;

   overriding
   procedure Read
     (Stream : in out Stream_Type;
      Item   : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
     with Post =>
       (declare
           Num_Read : constant Stream_Element_Count :=
             Stream_Element_Count'Min
               (Element_Count (Stream)'Old, Item'Length);
        begin
           Last = Num_Read + Item'First - 1 and
           Element_Count (Stream) =
             Element_Count (Stream)'Old - Num_Read);

   overriding
   procedure Write
     (Stream : in out Stream_Type;
      Item   : in Stream_Element_Array)
     with Post =>
            Element_Count (Stream) =
              Element_Count (Stream)'Old + Item'Length;

   overriding
   function Element_Count (Stream : Stream_Type)
     return Stream_Element_Count;

   overriding
   procedure Clear (Stream : in out Stream_Type)
     with Post => Element_Count (Stream) = 0;

private
   --  The elements are in a list of blocks, so that nothing has to be moved,
   --  and there is no limit from the size of one array

   Block_Size : constant := 1024;

   type Block;
   type Block_Access is access Block;
   type Block is limited record
      Next : Block_Access;
      Data : Stream_Element_Array (1 .. Block_Size);
   end record;

   type Block_List is new Ada.Finalization.Limited_Controlled with record
      Head, Tail : Block_Access;
      --  Both are null, or designate the first and the last block
   end record;

   overriding procedure Finalize (List : in out Block_List);

   type Stream_Type is new Storage_Stream_Type with record
      Blocks : Block_List;
      First  : Stream_Element_Count := 1;
      --  Index of the first element in the first block
      Count  : Stream_Element_Count := 0;
   end record;
end Ada.Streams.Storage.Unbounded;
