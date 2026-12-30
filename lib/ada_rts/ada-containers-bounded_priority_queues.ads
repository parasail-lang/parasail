--  Ada.Containers.Bounded_Priority_Queues (RM A.18.31)

with System;
with Ada.Containers.Synchronized_Queue_Interfaces;

generic
   with package Queue_Interfaces is new
     Ada.Containers.Synchronized_Queue_Interfaces (<>);
   type Queue_Priority is private;
   with function Get_Priority
     (Element : Queue_Interfaces.Element_Type) return Queue_Priority is <>;
   with function Before
     (Left, Right : Queue_Priority) return Boolean is <>;
   Default_Capacity : Count_Type;
   Default_Ceiling  : System.Any_Priority := System.Priority'Last;
package Ada.Containers.Bounded_Priority_Queues
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   package Implementation is
      type Element_Array is
        array (Count_Type range <>) of Queue_Interfaces.Element_Type;
   end Implementation;

   --  The RM gives Current_Use and Peak_Use the aspect Nonblocking, which
   --  9.5 (21/5) does not allow for protected operations
   protected type Queue
     (Capacity : Count_Type := Default_Capacity;
      Ceiling  : System.Any_Priority := Default_Ceiling)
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
      Items  : Implementation.Element_Array (1 .. Capacity);
      --  The first Length elements are used, the head of the queue is the last
      Length : Count_Type := 0;
      Peak   : Count_Type := 0;
   end Queue;

end Ada.Containers.Bounded_Priority_Queues;
