procedure Wrong_End is
   N : Integer := 0;
   type Point is record
      X, Y : Integer;
   end Point;
   type Pair is record
      A, B : Integer;
   end;
begin
   for I in 1 .. 3 loop
      N := N + I;
   end for;
   while N > 0 loop
      N := N - 1;
   end;
   if N = 0 then
      N := 1;
   end;
   for I in 1 .. 3 loop
      N := N + I;
   end if;
end Wrong_End;
