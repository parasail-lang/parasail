--  Calendar, and the names from Ada 83

with Text_IO;
use Text_IO;
with Calendar;
use Calendar;
procedure Dates is
   T, U : Time;
   Y : Year_Number;
   M : Month_Number;
   D : Day_Number;
   S : Day_Duration;
   package DIO is new Fixed_IO (Duration);
begin
   T := Time_Of (2024, 2, 29, 3600.5);
   Split (T, Y, M, D, S);
   Put_Line (Y'Image & M'Image & D'Image);
   DIO.Put (S, 1, 3);
   New_Line;
   U := T + 86_400.0;
   Put_Line (Year (U)'Image & Month (U)'Image & Day (U)'Image);
   DIO.Put (U - T, 1, 1);
   New_Line;
   if T < U and U > T and T /= U and T = U - 86_400.0 then
      Put_Line ("ok");
   end if;
   for I in 1 .. 3 loop
      T := Time_Of ((case I is when 1 => 1901, when 2 => 2399,
        when others => 2150), 12, 31, 0.0);
      Split (T, Y, M, D, S);
      Put_Line (Y'Image & M'Image & D'Image);
   end loop;
   begin
      T := Time_Of (2023, 2, 30 - 1);
      Put_Line ("bad");
   exception
      when Time_Error =>
         Put_Line ("time error");
   end;
   begin
      T := Time_Of (2399, 12, 31) + 86_400.0;
      Put_Line ("bad");
   exception
      when Time_Error =>
         Put_Line ("time error");
   end;
end Dates;
