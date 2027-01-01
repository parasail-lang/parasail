--  Ada.Dynamic_Priorities (RM D.5.1)
--  Priorities are recorded, but they have no effect on scheduling.

with System;
with Ada.Task_Identification;

package Ada.Dynamic_Priorities
  with Preelaborate, Nonblocking, Global => in out synchronized
is

   procedure Set_Priority
     (Priority : in System.Any_Priority;
      T        : in Ada.Task_Identification.Task_Id :=
        Ada.Task_Identification.Current_Task);

   function Get_Priority
     (T : Ada.Task_Identification.Task_Id :=
        Ada.Task_Identification.Current_Task) return System.Any_Priority;

end Ada.Dynamic_Priorities;
