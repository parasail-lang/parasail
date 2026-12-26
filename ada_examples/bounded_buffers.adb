package body Bounded_Buffers is

   protected body Buffer is

      entry Put (X : Item) when Count < Capacity is
      begin
         Items ((First + Count - 1) mod Capacity + 1) := X;
         Count := Count + 1;
      end Put;

      entry Get (X : out Item) when Count > 0 or Closed is
      begin
         if Count = 0 then
            raise End_Of_Data;
         end if;
         X := Items (First);
         First := First mod Capacity + 1;
         Count := Count - 1;
      end Get;

      procedure Close is
      begin
         Closed := True;
      end Close;

      function Length return Natural is (Count);

   end Buffer;

end Bounded_Buffers;
