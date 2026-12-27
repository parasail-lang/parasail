--  Several tasks that update shared variables
with Ada.Text_IO; use Ada.Text_IO;
with System.Atomic_Operations.Integer_Arithmetic;
with System.Atomic_Operations.Test_And_Set;
procedure Spin_Lock is
   use System.Atomic_Operations.Test_And_Set;
   type Count is range 0 .. 1_000_000 with Atomic;
   package Counts is new System.Atomic_Operations.Integer_Arithmetic (Count);

   Lock  : aliased Test_And_Set_Flag;
   Total : aliased Count := 0;
   Plain : Integer := 0;  --  Protected by Lock

   task type Worker;
   task body Worker is
   begin
      for I in 1 .. 500 loop
         Counts.Atomic_Add (Total, 1);
         while Atomic_Test_And_Set (Lock) loop
            delay 0.0;
         end loop;
         Plain := Plain + 1;
         Atomic_Clear (Lock);
      end loop;
   end Worker;
begin
   Put_Line (Atomic_Test_And_Set (Lock)'Image
             & ' ' & Atomic_Test_And_Set (Lock)'Image);
   Atomic_Clear (Lock);
   declare
      Workers : array (1 .. 8) of Worker;
   begin
      null;
   end;
   Put_Line (Total'Image & Plain'Image);
end Spin_Lock;
