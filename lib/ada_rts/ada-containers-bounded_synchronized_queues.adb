package body Ada.Containers.Bounded_Synchronized_Queues is

   protected body Queue is

      entry Enqueue (New_Item : in Queue_Interfaces.Element_Type)
        when Length < Capacity is
         --  Neither sum exceeds Count_Type'Last
         Room : constant Count_Type := Capacity - First;
      begin
         Items
           (if Length <= Room then First + Length else Length - Room) :=
             New_Item;
         Length := Length + 1;
         Peak := Count_Type'Max (Peak, Length);
      end Enqueue;

      entry Dequeue (Element : out Queue_Interfaces.Element_Type)
        when Length > 0 is
      begin
         Element := Items (First);
         First := (if First = Capacity then 1 else First + 1);
         Length := Length - 1;
      end Dequeue;

      function Current_Use return Count_Type is (Length);

      function Peak_Use return Count_Type is (Peak);

   end Queue;

end Ada.Containers.Bounded_Synchronized_Queues;
