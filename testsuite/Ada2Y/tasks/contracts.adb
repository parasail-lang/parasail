with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
--  Preconditions and postconditions of entries and protected subprograms.
--  A failed postcondition of a task entry is raised in the caller; whether it
--  is also raised in the task is not tested, since GNAT differs.
procedure Contracts is
   protected type Store (Max : Positive) is
      function Is_Full return Boolean;
      function Count return Natural;
      function Peek (I : Positive) return Integer
        with Pre => I <= Max, Post => Peek'Result /= 13;
      procedure Put (N : Integer)
        with Pre => N <= Max * 10, Post => Count = Count'Old + 1;
      procedure Bad (N : Integer)
        with Post => Count = Count'Old + 1;
      entry Get (N : out Integer)
        with Pre => Max < 100, Post => N /= 13 and then Count >= 0;
      entry Swap (N : in out Integer; Up : Boolean)
        with Pre => N > 0, Post => N > N'Old;
   private
      Items : Integer := 0;
      Last : Integer := 0;
   end Store;
   protected body Store is
      function Is_Full return Boolean is (Items = Max);
      function Count return Natural is (Items);
      function Peek (I : Positive) return Integer is (Last);
      procedure Put (N : Integer) is begin Items := Items + 1; Last := N; end Put;
      procedure Bad (N : Integer) is null;
      entry Get (N : out Integer) when Items > 0 is
      begin N := Last; Items := Items - 1; end Get;
      entry Swap (N : in out Integer; Up : Boolean) when True is
      begin if Up then N := N + 1; else N := N - 1; end if; end Swap;
   end Store;
   task Server is
      entry Twice (N : in out Integer)
        with Pre => N < 50, Post => N = 2 * N'Old;
   end Server;
   task body Server is
   begin
      loop
         begin
            select
               accept Twice (N : in out Integer) do
                  N := (if N = 7 then 15 else N * 2);
               end Twice;
            or
               terminate;
            end select;
         exception
            when Assertion_Error => null;
         end;
      end loop;
   end Server;
   S : Store (2);
   N : Integer;
   procedure Try (Name : String; P : access procedure) is
   begin
      P.all;
      Put_Line (Name & ": no exception");
   exception
      when Assertion_Error => Put_Line (Name & ": exception");
   end Try;
   procedure P1 is begin S.Put (1); end P1;
   procedure P2 is begin S.Bad (1); end P2;
   procedure P3 is begin S.Put (13); end P3;
   procedure P4 is begin N := S.Peek (1); end P4;
   procedure P5 is begin N := S.Peek (3); end P5;
   procedure P6 is begin S.Get (N); end P6;
   procedure P7 is begin N := 5; S.Swap (N, True); end P7;
   procedure P8 is begin N := 5; S.Swap (N, False); end P8;
   procedure P9 is begin N := 0; S.Swap (N, True); end P9;
   procedure T1 is begin N := 5; Server.Twice (N); Put_Line (N'Image); end T1;
   procedure T2 is begin N := 7; Server.Twice (N); end T2;
   procedure T3 is begin N := 50; Server.Twice (N); end T3;
begin
   Try ("Put", P1'Access);
   Try ("Bad", P2'Access);
   Try ("Put 13", P3'Access);
   Try ("Put, full", P1'Access);
   Try ("Peek", P4'Access);
   Try ("Peek 3", P5'Access);
   Try ("Get", P6'Access);
   Try ("Swap", P7'Access);
   Try ("Swap down", P8'Access);
   Try ("Swap 0", P9'Access);
   Try ("Twice", T1'Access);
   Try ("Twice, wrong", T2'Access);
   Try ("Twice, 50", T3'Access);
end Contracts;
