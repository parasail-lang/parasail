--  Operations of the run-time library that might block (RM 9.5)
with Ada.Containers.Vectors;
with Ada.Integer_Text_IO;
with Ada.Synchronous_Task_Control;
with Ada.Task_Identification;
with Ada.Text_IO;
procedure Library is
   function Slow_Equal (Left, Right : Integer) return Boolean;
   package Vectors is new Ada.Containers.Vectors
     (Positive, Integer, Slow_Equal);
   Flag : Ada.Synchronous_Task_Control.Suspension_Object;

   function Slow_Equal (Left, Right : Integer) return Boolean is
     (Left = Right);

   procedure P (V : in out Vectors.Vector; N : out Natural) with Nonblocking;
   procedure P (V : in out Vectors.Vector; N : out Natural) is
      Text : String (1 .. 10);
   begin
      Ada.Text_IO.Put (Text);                               --  blocks
      Ada.Integer_Text_IO.Put (1);                          --  blocks
      Ada.Integer_Text_IO.Put (Text, 1);                    --  OK
      Ada.Synchronous_Task_Control.Set_True (Flag);         --  OK
      Ada.Synchronous_Task_Control.Suspend_Until_True (Flag);  --  blocks
      Ada.Task_Identification.Abort_Task
        (Ada.Task_Identification.Current_Task);             --  blocks
      N := Natural (V.Length);                              --  OK
      V.Append (3);                                         --  Slow_Equal
      N := V.Find_Index (3);                                --  Slow_Equal
   end P;
begin
   null;
end Library;
