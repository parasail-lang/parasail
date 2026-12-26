procedure Joined_Words is
   N : Integer := 0;
begin
   if N = 0 then
      N := 1;
   elseif N = 1 then
      N := 2;
   elif N = 2 then
      N := 3;
   endif;
   loop
      exit;
   endloop;
end Joined_Words;
