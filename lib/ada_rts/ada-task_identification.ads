--  Ada.Task_Identification (RM C.7.1)
--  T'Identity and E'Caller are the numbers used by
--  interpreter/psc-interpreter-tasking.adb.

private with Ada.Strings.Text_Buffers;
package Ada.Task_Identification
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   type Task_Id is private;
   Null_Task_Id : constant Task_Id;

   --  "=" is the predefined one of the full type

   function Image                  (T : Task_Id) return String;
   function Current_Task     return Task_Id;
   function Environment_Task return Task_Id;
   procedure Abort_Task            (T : in Task_Id)
     with Nonblocking => False;

   function Is_Terminated          (T : Task_Id) return Boolean;
   function Is_Callable            (T : Task_Id) return Boolean;
   function Activation_Is_Complete (T : Task_Id) return Boolean;

private
   type Task_Id is new Integer with Put_Image => Put_Image;
   procedure Put_Image
     (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      Arg    : in Task_Id);
   Null_Task_Id : constant Task_Id := 0;
end Ada.Task_Identification;
