--  Each call has its own instance of a package

with Report;
use Report;
procedure Recursion is
   L : Integer := 5;
   procedure P (N : Integer) is
      M : Integer := N * 10;
      package IO is
         W : Integer := M;
         procedure Show (X : Integer);
      end IO;
      package body IO is
         Cnt : Integer := N;
         procedure Show (X : Integer) is
         begin
            Cnt := Cnt + 1;
            L := L + 1;
            M := M + 1;
            Comment (Integer'Image (X) & Integer'Image (W) &
              Integer'Image (Cnt) & Integer'Image (M) & Integer'Image (L));
         end Show;
      end IO;
   begin
      IO.Show (1);
      IO.Show (2);
      if N > 1 then
         P (N - 1);
      end if;
      IO.Show (3);
      IO.W := 0;
      IO.Show (4);
   end P;
begin
   P (2);
end Recursion;
