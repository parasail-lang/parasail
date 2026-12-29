package body Ada.Dynamic_Priorities is

   procedure Set
     (T : Ada.Task_Identification.Task_Id; Priority : Integer)
     with Import, External_Name => "#task_set_priority";
   function Get (T : Ada.Task_Identification.Task_Id) return Integer
     with Import, External_Name => "#task_get_priority";

   procedure Check (T : Ada.Task_Identification.Task_Id) is
   begin
      if Ada.Task_Identification.Is_Terminated (T) then
         raise Tasking_Error;
      end if;
   end Check;

   procedure Set_Priority
     (Priority : in System.Any_Priority;
      T        : in Ada.Task_Identification.Task_Id :=
        Ada.Task_Identification.Current_Task) is
   begin
      if not Ada.Task_Identification.Is_Terminated (T) then
         Set (T, Priority);
      end if;
   end Set_Priority;

   function Get_Priority
     (T : Ada.Task_Identification.Task_Id :=
        Ada.Task_Identification.Current_Task) return System.Any_Priority is
   begin
      Check (T);
      return Get (T);
   end Get_Priority;

end Ada.Dynamic_Priorities;
