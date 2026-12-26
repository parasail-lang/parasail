--  Loops of all kinds, with exit and loop names
with Ada.Text_IO; use Ada.Text_IO;
procedure Loops is
   type Seat is mod 5;
   type Color is (Red, Green, Blue);
   Count : Natural := 0;
   N : Integer := 27;
   Low : constant Integer := 5;
   High : constant Integer := 3;
begin
   for I in 1 .. 5 loop Put (I'Image); end loop;
   New_Line;
   for I in reverse 1 .. 5 loop Put (I'Image); end loop;
   New_Line;
   for I in Low .. High loop Put_Line ("never"); end loop;
   for C in Color loop Put (C'Image & " "); end loop;
   New_Line;
   for C in reverse Color range Green .. Blue loop Put (C'Image & " "); end loop;
   New_Line;
   --  The last value of the type must end the loop
   for S in Seat loop Put (S'Image); end loop;
   New_Line;
   for C in Character'Val (253) .. Character'Last loop
      Count := Count + 1;
   end loop;
   Put_Line (Count'Image);
   while N /= 1 loop
      N := (if N mod 2 = 0 then N / 2 else 3 * N + 1);
      Count := Count + 1;
   end loop;
   Put_Line (Count'Image);
   Outer :
   for I in 2 .. 20 loop
      for J in 2 .. I - 1 loop
         if I mod J = 0 then
            goto Continue;
         end if;
         exit Outer when I * J > 200;
      end loop;
      Put (I'Image);
      <<Continue>>
   end loop Outer;
   New_Line;
   loop
      N := N - 10;
      exit when N < -25;
   end loop;
   Put_Line (N'Image);
end Loops;
