with Ada.Unchecked_Deallocation;

package body Ada.Streams.Storage.Unbounded is

   --  Elements are copied by loops, since the interpreter needs more time for
   --  slices

   procedure Free is new Ada.Unchecked_Deallocation (Block, Block_Access);

   procedure Remove_First (List : in out Block_List)
     with Pre => List.Head /= null;

   procedure Remove_First (List : in out Block_List) is
      Old : Block_Access := List.Head;
   begin
      List.Head := Old.Next;
      if List.Head = null then
         List.Tail := null;
      end if;
      Free (Old);
   end Remove_First;

   overriding procedure Finalize (List : in out Block_List) is
   begin
      while List.Head /= null loop
         Remove_First (List);
      end loop;
   end Finalize;

   overriding
   procedure Read
     (Stream : in out Stream_Type;
      Item   : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      Num_Read : constant Stream_Element_Count :=
        Stream_Element_Count'Min (Stream.Count, Item'Length);
      Done     : Stream_Element_Count := 0;
      Part     : Stream_Element_Count;
   begin
      Last := Num_Read + Item'First - 1;
      --  Constraint_Error for Stream_Element_Offset'First - 1 (RM 13.13.1(40))

      while Done < Num_Read loop
         if Stream.First > Block_Size then
            Remove_First (Stream.Blocks);
            Stream.First := 1;
         end if;
         Part := Stream_Element_Count'Min
           (Num_Read - Done, Block_Size - Stream.First + 1);
         for I in 0 .. Part - 1 loop
            Item (Item'First + Done + I) :=
              Stream.Blocks.Head.Data (Stream.First + I);
         end loop;
         Stream.First := Stream.First + Part;
         Done := Done + Part;
      end loop;

      Stream.Count := Stream.Count - Num_Read;
      if Stream.Count = 0 then
         Clear (Stream);
      end if;
   end Read;

   overriding
   procedure Write
     (Stream : in out Stream_Type;
      Item   : in Stream_Element_Array)
   is
      Done : Stream_Element_Count := 0;
      Next : Stream_Element_Count;
      --  Where the next element goes in the last block
      Part : Stream_Element_Count;
   begin
      while Done < Item'Length loop
         Next := (Stream.First - 1 + Stream.Count) mod Block_Size + 1;
         if Stream.Blocks.Tail = null then
            Stream.Blocks.Tail := new Block;
            Stream.Blocks.Head := Stream.Blocks.Tail;
         elsif Next = 1 and then Stream.Count > 0 then
            Stream.Blocks.Tail.Next := new Block;
            Stream.Blocks.Tail := Stream.Blocks.Tail.Next;
         end if;
         Part := Stream_Element_Count'Min
           (Item'Length - Done, Block_Size - Next + 1);
         for I in 0 .. Part - 1 loop
            Stream.Blocks.Tail.Data (Next + I) :=
              Item (Item'First + Done + I);
         end loop;
         Stream.Count := Stream.Count + Part;
         Done := Done + Part;
      end loop;
   end Write;

   overriding
   function Element_Count (Stream : Stream_Type) return Stream_Element_Count is
     (Stream.Count);

   overriding
   procedure Clear (Stream : in out Stream_Type) is
   begin
      --  The last block is kept for more elements
      while Stream.Blocks.Head /= Stream.Blocks.Tail loop
         Remove_First (Stream.Blocks);
      end loop;
      Stream.First := 1;
      Stream.Count := 0;
   end Clear;

end Ada.Streams.Storage.Unbounded;
