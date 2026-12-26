procedure Else_If is
   N : Integer := 0;
begin
   if N = 0 then
      N := 1;
   else if N = 1 then
      N := 2;
   else
      N := 3;
   end if;
   N := 4;
end Else_If;
