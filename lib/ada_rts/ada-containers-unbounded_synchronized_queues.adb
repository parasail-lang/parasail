with Ada.Unchecked_Deallocation;

package body Ada.Containers.Unbounded_Synchronized_Queues is

   package body Implementation is

      procedure Free is new Ada.Unchecked_Deallocation (Node, Node_Access);

      procedure Append
        (List : in out List_Type; New_Item : Queue_Interfaces.Element_Type)
      is
         New_Node : constant Node_Access :=
           new Node'(Item => New_Item, Next => null);
      begin
         if List.Tail = null then
            List.Head := New_Node;
         else
            List.Tail.Next := New_Node;
         end if;
         List.Tail := New_Node;
         List.Count := List.Count + 1;
         List.Max_Count := Count_Type'Max (List.Max_Count, List.Count);
      end Append;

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
         end if;
         List.Count := List.Count - 1;
         Free (Old);
      end Remove_First;

      function Length (List : List_Type) return Count_Type is (List.Count);

      function Peak (List : List_Type) return Count_Type is (List.Max_Count);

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
         List.Append (New_Item);
      end Enqueue;

      entry Dequeue (Element : out Queue_Interfaces.Element_Type)
        when List.Length > 0 is
      begin
         List.Remove_First (Element);
      end Dequeue;

      function Current_Use return Count_Type is (List.Length);

      function Peak_Use return Count_Type is (List.Peak);

   end Queue;

end Ada.Containers.Unbounded_Synchronized_Queues;
