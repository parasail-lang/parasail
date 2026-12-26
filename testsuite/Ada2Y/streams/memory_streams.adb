package body Memory_Streams is
   procedure Read
     (Stream : in out Memory_Stream; Item : out Stream_Element_Array;
      Last : out Stream_Element_Offset)
   is
      Count : constant Stream_Element_Offset :=
        Stream_Element_Offset'Min
          (Item'Length, Stream.Last - Stream.First + 1);
   begin
      for I in 1 .. Count loop
         Item (Item'First + I - 1) := Stream.Data (Stream.First + I - 1);
      end loop;
      Stream.First := Stream.First + Count;
      Last := Item'First + Count - 1;
   end Read;

   procedure Write
     (Stream : in out Memory_Stream; Item : in Stream_Element_Array) is
   begin
      for E of Item loop
         Stream.Last := Stream.Last + 1;
         Stream.Data (Stream.Last) := E;
      end loop;
   end Write;

   function Used (Stream : Memory_Stream) return Integer is
     (Integer (Stream.Last - Stream.First + 1));
end Memory_Streams;
