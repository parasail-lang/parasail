procedure Missing_Inner_End is
   N : Integer := 0;
begin
   if N = 0 then
      if N = 1 then
         N := 2;
   end if;
   N := 3;
   while N > 0 loop
      N := N - 1;
      loop
         exit;
   end loop;
   N := 4;
end Missing_Inner_End;
