--  Goto statements

with Ada.Text_IO; use Ada.Text_IO;
procedure Gotos is
   I : Integer := 0;
   N : Integer := 0;
   function Find (X : Integer) return Integer is
   begin
      for J in 1 .. 10 loop
         if J = X then
            goto Found;
         end if;
      end loop;
      return -1;
      <<Found>>
      return X * 2;
   end Find;
begin
   <<Top>>
   I := I + 1;
   if I < 4 then
      goto Top;
   end if;
   Put_Line (Integer'Image (I));
   for J in 1 .. 6 loop
      if J mod 2 = 0 then
         goto Continue;
      end if;
      exit when J > 4;
      N := N + J;
      <<Continue>>
      null;
   end loop;
   Put_Line (Integer'Image (N));
   Put_Line (Integer'Image (Find (3)) & Integer'Image (Find (30)));
   loop
      N := N + 1;
      begin
         if N = 7 then
            raise Constraint_Error;
         elsif N > 9 then
            goto Done;
         end if;
      exception
         when Constraint_Error =>
            Put_Line ("handler");
            goto Again;
      end;
      Put_Line ("loop" & Integer'Image (N));
      <<Again>>
   end loop;
   <<Done>> <<Unused>>
   Put_Line ("done");
end Gotos;
