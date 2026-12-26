procedure Extra_Tokens is
   X : Integer := 1;;
begin
   if X = 1 then;
      X := 2;
   else;
      X := 3;
   end if;
   for I in 1 .. 3 loop;
      X := X + + I;
   end loop;
   X := X X;
end Extra_Tokens;
