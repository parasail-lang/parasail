--  What a nonblocking program unit can't contain (RM 9.5)
with Ada.Text_IO;
procedure Units is
   task type Worker is
      entry Start;
   end Worker;
   task body Worker is
   begin
      accept Start;
   end Worker;

   type Team is record
      Size   : Natural := 0;
      Leader : Worker;
   end record;
   type Worker_Ref is access Worker;
   type Action is access procedure (N : Integer);

   function Slow (N : Integer) return Integer is
   begin
      delay 0.0;
      return N;
   end Slow;
   function Fast (N : Integer) return Integer is (N) with Nonblocking;
   function Always return Boolean is (True);

   package Free with Nonblocking is
      A : Integer := Fast (1);
      B : Integer := Slow (1);                 --  blocks
      W : Worker;                              --  a task
      procedure P (Act : Action; Ref : in out Worker_Ref);
      procedure Q with Nonblocking => False;
      generic
         with procedure Visit;
      procedure Twice;
      protected Lock is
         procedure Set;
         procedure Get with Nonblocking;       --  not allowed
         entry Wait;
      private
         Is_Set : Boolean := False;
      end Lock;
   end Free;

   package body Free is
      procedure P (Act : Action; Ref : in out Worker_Ref) is
         T : Team;                             --  has a task
         package Local is
            C : Integer := Slow (3);           --  blocks
         end Local;
      begin
         if Slow (2) = 2 and then Fast (3) = 3 then   --  blocks
            Act (1);                           --  blocks
         end if;
         case Slow (1) is                      --  blocks
            when 1 => Q;                       --  blocks
            when others => null;
         end case;
         Ref := new Worker;                    --  a task
         Ref.Start;                            --  blocks
         Ada.Text_IO.New_Line;                 --  blocks
      exception
         when others =>
            abort W;                           --  aborts
      end P;

      procedure Q is
      begin
         delay 0.0;
      end Q;

      procedure Twice is
      begin
         Visit;
         Visit;
      end Twice;

      protected body Lock is
         procedure Set is
         begin
            Is_Set := Slow (1) = 1;            --  blocks
         end Set;
         procedure Get is null;
         entry Wait when Is_Set is
         begin
            Q;                                 --  blocks
         end Wait;
      end Lock;
   end Free;

   procedure Bad_Value with Nonblocking => Always;    --  not static
   procedure Bad_Value is null;

   type Level is range 1 .. 10 with Nonblocking;
   subtype Low is Level range 1 .. 3 with Nonblocking => False;  --  not allowed
begin
   null;
end Units;
