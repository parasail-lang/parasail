package body Ada.Task_Identification is

   procedure Check (T : Task_Id) is
   begin
      if T = Null_Task_Id then
         raise Program_Error with "null Task_Id";
      end if;
   end Check;

   function Image (T : Task_Id) return String is
      Img : constant String := Integer'Image (Integer (T));
   begin
      if T = Null_Task_Id then
         return "";
      elsif T = Environment_Task then
         return "main_task";
      end if;
      return "task_" & Img (2 .. Img'Last);
   end Image;

   function Current_Task return Task_Id is
     (Task_Id (A2X.Core.Tasking.Current));

   function Environment_Task return Task_Id is (1);
   --  The first number is given to the environment task

   procedure Abort_Task (T : in Task_Id) is
   begin
      Check (T);
      A2X.Core.Tasking.Abort_Task (Integer (T));
   end Abort_Task;

   function Is_Terminated (T : Task_Id) return Boolean is
   begin
      Check (T);
      return A2X.Core.Tasking.Terminated (Integer (T));
   end Is_Terminated;

   function Is_Callable (T : Task_Id) return Boolean is
   begin
      Check (T);
      return A2X.Core.Tasking.Callable (Integer (T));
   end Is_Callable;

   function Activation_Is_Complete (T : Task_Id) return Boolean is
      function Is_Active (T : Integer) return Boolean
        with Import, External_Name => "#task_is_active";
   begin
      Check (T);
      return Is_Active (Integer (T));
   end Activation_Is_Complete;

   procedure Put_Image
     (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      Arg    : in Task_Id) is
   begin
      Buffer.Put (Image (Arg));
   end Put_Image;

end Ada.Task_Identification;
