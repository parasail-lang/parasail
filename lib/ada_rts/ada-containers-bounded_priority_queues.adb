package body Ada.Containers.Bounded_Priority_Queues is

   protected body Queue is

      entry Enqueue (New_Item : in Queue_Interfaces.Element_Type)
        when Length < Capacity is
         I : Count_Type := Length + 1;
      begin
         --  Move those that remain in front of New_Item
         while I > 1
           and then not Before
             (Get_Priority (New_Item), Get_Priority (Items (I - 1)))
         loop
            Items (I) := Items (I - 1);
            I := I - 1;
         end loop;
         Items (I) := New_Item;
         Length := Length + 1;
         Peak := Count_Type'Max (Peak, Length);
      end Enqueue;

      entry Dequeue (Element : out Queue_Interfaces.Element_Type)
        when Length > 0 is
      begin
         Element := Items (Length);
         Length := Length - 1;
      end Dequeue;

      procedure Dequeue_Only_High_Priority
        (At_Least : in Queue_Priority;
         Element  : in out Queue_Interfaces.Element_Type;
         Success  : out Boolean) is
      begin
         Success := Length > 0
           and then not Before (At_Least, Get_Priority (Items (Length)));
         if Success then
            Element := Items (Length);
            Length := Length - 1;
         end if;
      end Dequeue_Only_High_Priority;

      function Current_Use return Count_Type is (Length);

      function Peak_Use return Count_Type is (Peak);

   end Queue;

end Ada.Containers.Bounded_Priority_Queues;
