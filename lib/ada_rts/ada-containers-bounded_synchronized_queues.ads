--  Ada.Containers.Bounded_Synchronized_Queues (RM A.18.29)

with System;
with Ada.Containers.Synchronized_Queue_Interfaces;

generic
   with package Queue_Interfaces is new
     Ada.Containers.Synchronized_Queue_Interfaces (<>);
   Default_Capacity : Count_Type;
   Default_Ceiling  : System.Any_Priority := System.Priority'Last;
package Ada.Containers.Bounded_Synchronized_Queues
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
      overriding entry Dequeue
        (Element : out Queue_Interfaces.Element_Type);
      overriding function Current_Use return Count_Type
        with Global => null, Use_Formal => null;
      overriding function Peak_Use return Count_Type
        with Global => null, Use_Formal => null;
   private
      Items  : Implementation.Element_Array (1 .. Capacity);
      First  : Count_Type := 1;  --  Position of the head of the queue
      Length : Count_Type := 0;
      Peak   : Count_Type := 0;
   end Queue;

end Ada.Containers.Bounded_Synchronized_Queues;
