with Ada.Text_IO; use Ada.Text_IO;
--  An anonymous object is finalized only after its tasks have terminated,
--  RM 9.3 (5).  GNAT does not wait for them.
procedure Task_Results is
   task type Worker;
   task body Worker is
   begin
      delay 0.05;
      Put_Line ("  worker is done");
   end Worker;
   type Job is limited record
      Number : Integer := 0;
      Work   : Worker;
   end record;
   type Pair is limited record
      W : Worker;
      N : Integer;
   end record;
   function F (N : Integer) return Job is
   begin
      return J : Job do
         J.Number := N;
      end return;
   end F;
   function G (J : Job) return Integer is (J.Number);
   N : Integer;
begin
   Put_Line ("selection");
   N := F (1).Number;
   Put_Line ("after" & N'Image);
   N := G (F (2));
   Put_Line ("after parameter" & N'Image);
   if F (3).Number = 3 then
      Put_Line ("condition");
   end if;
   declare
      P : Pair := (W => <>, N => F (4).Number);
   begin
      Put_Line ("block" & P.N'Image);
   end;
   Put_Line ("end of block");
   for I in 1 .. F (2).Number loop
      Put_Line ("loop" & I'Image);
   end loop;
end Task_Results;
