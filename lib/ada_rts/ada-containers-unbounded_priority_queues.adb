with Ada.Unchecked_Deallocation;

package body Ada.Containers.Unbounded_Priority_Queues is

   package body Implementation is

      procedure Free is new Ada.Unchecked_Deallocation (Node, Node_Access);

      procedure Insert
        (List : in out List_Type; New_Item : Queue_Interfaces.Element_Type)
      is
         New_Node : constant Node_Access :=
           new Node'(Item => New_Item, Next => null, Prev => List.Tail);
      begin
         while New_Node.Prev /= null
           and then Before
             (Get_Priority (New_Item), Get_Priority (New_Node.Prev.Item))
         loop
            New_Node.Next := New_Node.Prev;
            New_Node.Prev := New_Node.Prev.Prev;
         end loop;
         if New_Node.Prev = null then
            List.Head := New_Node;
         else
            New_Node.Prev.Next := New_Node;
         end if;
         if New_Node.Next = null then
            List.Tail := New_Node;
         else
            New_Node.Next.Prev := New_Node;
         end if;
         List.Count := List.Count + 1;
         List.Max_Count := Count_Type'Max (List.Max_Count, List.Count);
      end Insert;

      procedure Remove_First
        (List : in out List_Type;
         Element : out Queue_Interfaces.Element_Type)
      is
         Old : Node_Access := List.Head;
      begin
         Element := Old.Item;
         List.Head := Old.Next;
         if List.Head = null then
            List.Tail := null;
         else
            List.Head.Prev := null;
         end if;
         List.Count := List.Count - 1;
         Free (Old);
      end Remove_First;

      function Length (List : List_Type) return Count_Type is (List.Count);

      function Peak (List : List_Type) return Count_Type is (List.Max_Count);

      function First (List : List_Type) return Queue_Interfaces.Element_Type
      is (List.Head.Item);

      overriding procedure Finalize (List : in out List_Type) is
         Old : Node_Access;
      begin
         while List.Head /= null loop
            Old := List.Head;
            List.Head := Old.Next;
            Free (Old);
         end loop;
         List.Tail := null;
         List.Count := 0;
      end Finalize;

   end Implementation;

   protected body Queue is

      entry Enqueue (New_Item : in Queue_Interfaces.Element_Type)
        when True is
      begin
         List.Insert (New_Item);
      end Enqueue;

      entry Dequeue (Element : out Queue_Interfaces.Element_Type)
        when List.Length > 0 is
      begin
         List.Remove_First (Element);
      end Dequeue;

      procedure Dequeue_Only_High_Priority
        (At_Least : in Queue_Priority;
         Element  : in out Queue_Interfaces.Element_Type;
         Success  : out Boolean) is
      begin
         Success := List.Length > 0
           and then not Before (At_Least, Get_Priority (List.First));
         if Success then
            List.Remove_First (Element);
         end if;
      end Dequeue_Only_High_Priority;

      function Current_Use return Count_Type is (List.Length);

      function Peak_Use return Count_Type is (List.Peak);

   end Queue;

end Ada.Containers.Unbounded_Priority_Queues;
