--  Ada.Containers.Chunked_Iterators
--
--  Not in the RM.  It has the operations of a parallel iterator that are the
--  same for all containers.  A chunk is a sequence of elements that ends
--  where the next one begins.

with Ada.Containers.Tampering;
with Ada.Finalization;
with Ada.Iterator_Interfaces;

generic
   type Cursor is private;  --  No_Element is its default initial value
   with package Interfaces is new Ada.Iterator_Interfaces
     (Cursor => Cursor, others => <>);
   with function Has_Element (Position : Cursor) return Boolean is <>;
package Ada.Containers.Chunked_Iterators is
   pragma Preelaborate;

   type Cursor_Array is array (Positive range <>) of Cursor;
   type Cursor_Array_Access is access Cursor_Array;

   type Chunk_Table is new Ada.Finalization.Limited_Controlled with record
      Firsts : Cursor_Array_Access;
   end record;
   overriding procedure Finalize (Object : in out Chunk_Table);

   type Splitter is abstract new Interfaces.Parallel_Iterator with record
      Chunks : Chunk_Table;
      --  The first element of each chunk.  Null if it is not split.
      Mark   : Tampering.Mark;
      --  Prohibits tampering with the cursors of the container
   end record;

   overriding function Is_Split (Object : Splitter) return Boolean;
   overriding procedure Split_Into_Chunks
     (Object     : in out Splitter;
      Max_Chunks : in     Interfaces.Chunk_Index);
   --  Goes through the elements twice, to count them and to find the first
   --  ones
   overriding function Chunk_Count
     (Object : Splitter) return Interfaces.Chunk_Index;
   overriding function First
     (Object : Splitter; Chunk : Interfaces.Chunk_Index) return Cursor;
   overriding function Next
     (Object   : Splitter;
      Position : Cursor;
      Chunk    : Interfaces.Chunk_Index) return Cursor;

   procedure Check_Is_Split
     (Object : Splitter'Class; Is_Split : Boolean := True);
   --  Raise Program_Error if Object.Is_Split /= Is_Split.
   --  TBD: The class-wide preconditions of the interface ought to do this,
   --       but they are not inherited yet.

   function Chunk_Start (Chunk, Count, Length : Natural) return Natural is
     (Chunk * (Length / Count) + Natural'Min (Chunk, Length mod Count));
   --  Return the number of elements before a chunk, where the first one has
   --  number zero

end Ada.Containers.Chunked_Iterators;
