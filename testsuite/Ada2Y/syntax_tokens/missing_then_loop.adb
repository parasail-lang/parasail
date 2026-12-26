procedure Missing_Then_Loop is
   N : Integer := 0;
begin
   if N = 0
      N := 1;
   end if;
   for I in 1 .. 10
      N := N + I;
   end loop;
   while N > 0
      N := N - 1;
   end loop;
   if N = 1 then
      N := 2;
   elsif N = 2
      N := 3;
   end if;
end Missing_Then_Loop;
