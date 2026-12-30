--  Ada.Containers.Unbounded_Priority_Queues (RM A.18.30)

with System;
with Ada.Containers.Synchronized_Queue_Interfaces;
with Ada.Finalization;

generic
   with package Queue_Interfaces is new
     Ada.Containers.Synchronized_Queue_Interfaces (<>);
   type Queue_Priority is private;
   with function Get_Priority
     (Element : Queue_Interfaces.Element_Type) return Queue_Priority is <>;
   with function Before
     (Left, Right : Queue_Priority) return Boolean is <>;
   Default_Ceiling : System.Any_Priority := System.Priority'Last;
package Ada.Containers.Unbounded_Priority_Queues
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   package Implementation is
      type List_Type is new Ada.Finalization.Limited_Controlled with private;

      procedure Insert
        (List : in out List_Type; New_Item : Queue_Interfaces.Element_Type);
      --  Insert New_Item behind all elements that have a higher or an
      --  equivalent priority
      procedure Remove_First
        (List : in out List_Type;
         Element : out Queue_Interfaces.Element_Type)
        with Pre => List.Length > 0;
      function Length (List : List_Type) return Count_Type;
      function Peak (List : List_Type) return Count_Type;
      --  The greatest length that the list has had
      function First (List : List_Type) return Queue_Interfaces.Element_Type
        with Pre => List.Length > 0;
   private
      type Node;
      type Node_Access is access Node;
      type Node is record
         Item : Queue_Interfaces.Element_Type;
         Next : Node_Access;
         Prev : Node_Access;
      end record;

      type List_Type is new Ada.Finalization.Limited_Controlled with record
         Head, Tail : Node_Access;
         Count      : Count_Type := 0;
         Max_Count  : Count_Type := 0;
      end record;
      overriding procedure Finalize (List : in out List_Type);
   end Implementation;

   --  The RM gives Current_Use and Peak_Use the aspect Nonblocking, which
   --  9.5 (21/5) does not allow for protected operations
   protected type Queue
     (Ceiling : System.Any_Priority := Default_Ceiling)
     with Priority => Ceiling
   is new Queue_Interfaces.Queue with
      overriding entry Enqueue
        (New_Item : in Queue_Interfaces.Element_Type);
      --  Elements with equivalent priorities keep the order of insertion
      overriding entry Dequeue
        (Element : out Queue_Interfaces.Element_Type);
      not overriding procedure Dequeue_Only_High_Priority
        (At_Least : in Queue_Priority;
         Element  : in out Queue_Interfaces.Element_Type;
         Success  : out Boolean);
      overriding function Current_Use return Count_Type
        with Global => null, Use_Formal => null;
      overriding function Peak_Use return Count_Type
        with Global => null, Use_Formal => null;
   private
      List : Implementation.List_Type;
   end Queue;

end Ada.Containers.Unbounded_Priority_Queues;
