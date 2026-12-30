package body Ada.Streams.Storage.Bounded is

   overriding
   procedure Read
     (Stream : in out Stream_Type;
      Item   : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      Num_Read : constant Stream_Element_Count :=
        Stream_Element_Count'Min (Stream.Count, Item'Length);
      Next     : Stream_Element_Count := Stream.First;
   begin
      Last := Num_Read + Item'First - 1;
      --  Constraint_Error for Stream_Element_Offset'First - 1 (RM 13.13.1(40))

      for I in Item'First .. Last loop
         Item (I) := Stream.Data (Next);
         Next := (if Next = Stream.Max_Elements then 1 else Next + 1);
      end loop;
      Stream.First := Next;
      Stream.Count := Stream.Count - Num_Read;
   end Read;

   overriding
   procedure Write
     (Stream : in out Stream_Type;
      Item   : in Stream_Element_Array)
   is
      Next : Stream_Element_Count;
      --  Where the next element goes
   begin
      if Item'Length > 0 then
         Next := (Stream.First - 1 + Stream.Count) mod Stream.Max_Elements + 1;
         for Element of Item loop
            Stream.Data (Next) := Element;
            Next := (if Next = Stream.Max_Elements then 1 else Next + 1);
         end loop;
         Stream.Count := Stream.Count + Item'Length;
      end if;
   end Write;

   overriding
   function Element_Count (Stream : Stream_Type) return Stream_Element_Count is
     (Stream.Count);

   overriding
   procedure Clear (Stream : in out Stream_Type) is
   begin
      Stream.First := 1;
      Stream.Count := 0;
   end Clear;

end Ada.Streams.Storage.Bounded;
