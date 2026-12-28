--  Ada.Synchronous_Task_Control (RM D.10)

package Ada.Synchronous_Task_Control
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   type Suspension_Object is limited private;

   procedure Set_True  (S : in out Suspension_Object);
   procedure Set_False (S : in out Suspension_Object);
   function Current_State (S : Suspension_Object) return Boolean;
   procedure Suspend_Until_True (S : in out Suspension_Object)
     with Nonblocking => False;

private
   protected type Suspension_Object is
      entry Suspend;
      procedure Set (Value : Boolean);
      procedure Check_Alone;
      function State return Boolean;
   private
      Is_True : Boolean := False;
   end Suspension_Object;
end Ada.Synchronous_Task_Control;
