procedure Missing_End is
   N : Integer := 0;

   procedure One is
   begin
      if N = 0 then
         N := 1;
      N := N + 1;
   end One;

   procedure Two is
   begin
      for I in 1 .. 3 loop
         if N = I then
            N := 0;
      end loop;
   end Two;

   procedure Three is
   begin
      case N is
         when 1 => N := 2;
         when others => null;
      Two;
   end Three;
begin
   One;
   Three;
end Missing_End;
