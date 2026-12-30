--  The queue containers, RM A.18.27 to A.18.31
with Ada.Text_IO; use Ada.Text_IO;
with System;
with Ada.Containers.Synchronized_Queue_Interfaces;
with Ada.Containers.Unbounded_Synchronized_Queues;
with Ada.Containers.Bounded_Synchronized_Queues;
with Ada.Containers.Unbounded_Priority_Queues;
with Ada.Containers.Bounded_Priority_Queues;
procedure Queues is
   use Ada.Containers;

   type Job is record
      Urgency : Natural := 0;
      Name    : Character := ' ';
   end record;
   function Urgency_Of (J : Job) return Natural is (J.Urgency);

   package Interfaces is new Synchronized_Queue_Interfaces (Job);
   package Unbounded is new Unbounded_Synchronized_Queues (Interfaces);
   package Bounded is new Bounded_Synchronized_Queues
     (Interfaces, Default_Capacity => 3);
   package Unbounded_Priority is new Unbounded_Priority_Queues
     (Interfaces, Queue_Priority => Natural, Get_Priority => Urgency_Of,
      Before => ">");
   package Bounded_Priority is new Bounded_Priority_Queues
     (Interfaces, Queue_Priority => Natural, Get_Priority => Urgency_Of,
      Before => ">", Default_Capacity => 6);

   procedure Fill (Q : in out Interfaces.Queue'Class; Names : String) is
   begin
      for I in Names'Range loop
         Q.Enqueue ((Urgency => (I * 7) mod 3, Name => Names (I)));
      end loop;
   end Fill;

   procedure Drain (Q : in out Interfaces.Queue'Class) is
      J : Job;
   begin
      Put (Q.Current_Use'Image & Q.Peak_Use'Image & ":");
      while Q.Current_Use > 0 loop
         Q.Dequeue (J);
         Put (' ' & J.Name & J.Urgency'Image);
      end loop;
      Put_Line (";" & Q.Current_Use'Image & Q.Peak_Use'Image);
   end Drain;

   U  : Unbounded.Queue;
   B  : Bounded.Queue;
   B5 : Bounded.Queue (Capacity => 5, Ceiling => System.Priority'Last);
   UP : Unbounded_Priority.Queue;
   BP : Bounded_Priority.Queue;
begin
   Fill (U, "abcdef");
   Drain (U);
   Fill (U, "xy");
   Drain (U);
   Fill (UP, "abcdefghi");
   Drain (UP);
   Fill (BP, "abcdef");
   Drain (BP);

   --  Full and empty bounded queues, and wrapping around
   for I in 1 .. 4 loop
      select
         B.Enqueue ((I, Character'Val (96 + I)));
      else
         Put_Line ("full at" & I'Image);
      end select;
   end loop;
   for I in 5 .. 9 loop
      declare
         J : Job;
      begin
         B.Dequeue (J);
         Put (J.Name);
         B.Enqueue ((I, Character'Val (96 + I)));
      end;
   end loop;
   New_Line;
   Drain (B);
   declare
      J : Job;
   begin
      select
         B.Dequeue (J);
      or
         delay 0.01;
         Put_Line ("empty");
      end select;
   end;

   --  Only elements with a high priority
   declare
      J  : Job := (77, '-');
      OK : Boolean;
   begin
      Fill (UP, "abcd");
      Fill (BP, "abcd");
      loop
         UP.Dequeue_Only_High_Priority (1, J, OK);
         exit when not OK;
         Put (J.Name & J.Urgency'Image);
      end loop;
      Put_Line (";" & J.Name & UP.Current_Use'Image);
      loop
         BP.Dequeue_Only_High_Priority (2, J, OK);
         exit when not OK;
         Put (J.Name & J.Urgency'Image);
      end loop;
      Put_Line (";" & J.Name & BP.Current_Use'Image);
   end;

   --  Producers that have to wait for the consumer
   declare
      Total : Natural := 0;
      J     : Job;

      task type Producer (First : Natural);
      task body Producer is
      begin
         for I in First .. First + 19 loop
            B5.Enqueue ((I, 'p'));
         end loop;
      end Producer;
      P1 : Producer (1);
      P2 : Producer (21);
      P3 : Producer (41);
   begin
      for I in 1 .. 60 loop
         B5.Dequeue (J);
         Total := Total + J.Urgency;
      end loop;
      Put_Line (Total'Image & B5.Current_Use'Image
        & Boolean'Image (B5.Peak_Use <= 5));
   end;
end Queues;
