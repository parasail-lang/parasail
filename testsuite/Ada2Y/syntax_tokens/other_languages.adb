procedure Other_Languages is
   X, Y : Integer := 0;
begin
   if X == 1 then
      Y := 1;
   end if;
   if X != 1 && Y != 2 then
      X += 1;
   end if;
   if X = 1 || Y =< 2 then
      Y := 0;
   end if;
end Other_Languages;
