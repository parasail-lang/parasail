--  Calls through access values in nonblocking units (RM 9.5)
procedure Access_Calls is
   type Action is access procedure (N : Integer);
   type Quiet is access procedure (N : Integer) with Nonblocking;
   type Act0 is access procedure;
   V : Action;
   procedure P (A : Action; B : Act0; C : Quiet;
                D : access procedure (N : Integer)) with Nonblocking is
      L : Action := A;
   begin
      A (1);           --  blocks
      A.all (2);       --  blocks
      B.all;           --  blocks
      L (3);           --  blocks
      V (4);           --  blocks
      C (5);
      D (6);           --  depends on the actual
   end P;
   package K with Nonblocking is
      procedure Q (A : Action);
   end K;
   package body K is
      procedure Q (A : Action) is
      begin
         A (1);        --  blocks
      end Q;
   end K;
begin
   null;
end Access_Calls;
