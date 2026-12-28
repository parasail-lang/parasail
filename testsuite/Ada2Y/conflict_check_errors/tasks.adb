--  Conflicts between tasks (RM 9.10.1)
with Ada.Text_IO; use Ada.Text_IO;
procedure Tasks is
   pragma Conflict_Check_Policy (Known_Conflict_Checks);

   type Row is array (1 .. 4) of Integer;
   A, B, C, D, E, F, G : Integer := 0;
   Items : Row := (others => 0);
   V     : Integer := 0 with Volatile;
   Ready : Boolean := False with Atomic;
   function Twice (N : Integer) return Integer is (2 * N) with Nonblocking;

   task type Worker (Number : Positive);
   task body Worker is
      Local : Integer := Number;
   begin
      Local := Local + Twice (E);
      Items (Number) := Local;          --  another component in each task
      Items (1) := Local;               --  ERROR
      A := A + Local;                   --  ERROR
   end Worker;

   task type Printer;
   task body Printer is
   begin
      Put_Line ("printing");            --  might block, and signal
      B := B + 1;
   end Printer;

   task Reader;
   task Writer is
      entry Start;
   end Writer;
   task Copier;
   task body Reader is
      X : Integer := A;                 --  ERROR: Worker updates it
   begin
      X := X + C + E;
      X := X + V;
      if Ready then
         X := X + D;
      end if;
   end Reader;
   task body Writer is
   begin
      accept Start;
      C := 1;
   end Writer;
   task body Copier is
   begin
      D := 1;                           --  ERROR: Reader reads it
      V := 1;
      Ready := True;
      parallel for I in Items'Range loop
         Items (I) := F;                --  I is not known to be 1
         G := 1;                        --  ERROR
      end loop;
   end Copier;

   procedure All_Tasks is
      pragma Conflict_Check_Policy (All_Conflict_Checks);
      procedure Safe (X : in out Integer) is null with Parallel_Calls;
      task type Any;
      task body Any is
         Mine : Row := (others => 0);
      begin
         Safe (A);
         Mine (1) := A;                 --  ERROR
         Items (Mine'First) := 1;       --  ERROR
         Ready := Mine (1) = 0;
         Put_Line (Integer'Image (B));  --  ERROR
      end Any;
   begin
      null;
   end All_Tasks;

   procedure One_After_The_Other is
   begin
      declare
         task First;
         task body First is
         begin
            F := 1;
         end First;
      begin
         null;
      end;
      declare
         task Second;
         task body Second is
         begin
            F := 2;                     --  First has ended
         end Second;
      begin
         null;
      end;
   end One_After_The_Other;
begin
   null;
end Tasks;
