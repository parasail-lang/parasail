--  Ada.Command_Line (RM A.15)
--
--  The arguments of an interpreted program are those after "-run", or after
--  "-command" and the name of the main procedure.

package Ada.Command_Line
  with Preelaborate, Nonblocking, Global => in out synchronized
is

   function Argument_Count return Natural;

   function Argument (Number : Positive) return String;

   function Command_Name return String;

   type Exit_Status is range -2 ** 31 .. 2 ** 31 - 1;

   Success : constant Exit_Status;
   Failure : constant Exit_Status;

   procedure Set_Exit_Status (Code : Exit_Status);

private

   Success : constant Exit_Status := 0;
   Failure : constant Exit_Status := 1;

end Ada.Command_Line;
