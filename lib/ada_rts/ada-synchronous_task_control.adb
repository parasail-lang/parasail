package body Ada.Synchronous_Task_Control is

   protected body Suspension_Object is

      entry Suspend when Is_True is
      begin
         Is_True := False;
      end Suspend;

      procedure Set (Value : Boolean) is
      begin
         Is_True := Value;
      end Set;

      procedure Check_Alone is
      begin
         if Suspend'Count > 0 then
            raise Program_Error with "a task is already suspended";
         end if;
      end Check_Alone;

      function State return Boolean is
      begin
         return Is_True;
      end State;

   end Suspension_Object;

   procedure Set_True (S : in out Suspension_Object) is
   begin
      S.Set (True);
   end Set_True;

   procedure Set_False (S : in out Suspension_Object) is
   begin
      S.Set (False);
   end Set_False;

   function Current_State (S : Suspension_Object) return Boolean is
   begin
      return S.State;
   end Current_State;

   procedure Suspend_Until_True (S : in out Suspension_Object) is
   begin
      S.Check_Alone;
      S.Suspend;
   end Suspend_Until_True;

end Ada.Synchronous_Task_Control;
