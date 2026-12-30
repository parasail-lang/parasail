--  Ada.Containers.Synchronized_Queue_Interfaces (RM A.18.27)

generic
   type Element_Type is private;
package Ada.Containers.Synchronized_Queue_Interfaces
  with Pure, Nonblocking, Global => null
is
   type Queue is synchronized interface;

   procedure Enqueue
     (Container : in out Queue; New_Item : in Element_Type) is abstract
     with Synchronization => By_Entry,
          Nonblocking => False,
          Global'Class => in out synchronized;
   procedure Dequeue
     (Container : in out Queue; Element : out Element_Type) is abstract
     with Synchronization => By_Entry,
          Nonblocking => False,
          Global'Class => in out synchronized;
   function Current_Use (Container : Queue) return Count_Type is abstract
     with Nonblocking, Global'Class => null, Use_Formal => null;
   function Peak_Use (Container : Queue) return Count_Type is abstract
     with Nonblocking, Global'Class => null, Use_Formal => null,
          Post'Class => Peak_Use'Result >= Current_Use (Container);
end Ada.Containers.Synchronized_Queue_Interfaces;
