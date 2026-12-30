--  Ada.Calendar uses the local time, and Ada.Calendar.Formatting UTC
with Ada.Calendar; use Ada.Calendar;
with Ada.Calendar.Formatting; use Ada.Calendar.Formatting;
with Ada.Calendar.Time_Zones; use Ada.Calendar.Time_Zones;
with Ada.Text_IO; use Ada.Text_IO;
procedure Local_Times is

   procedure Show (Date : Time) is
      Y : Year_Number; M : Month_Number; D : Day_Number; S : Day_Duration;
   begin
      Split (Date, Y, M, D, S);
      Put_Line (Image (Date, True) & " = " & Local_Image (Date)
        & Local_Time_Offset (Date)'Image & Y'Image & M'Image & D'Image
        & S'Image & " " & Day_Of_Week (Date)'Image);
      if Ada.Calendar.Time_Of (Y, M, D, S) /= Date then
         Put_Line ("Time_Of gives " & Image (Ada.Calendar.Time_Of (Y, M, D, S)));
      end if;
   end Show;

   Before : constant Time := Ada.Calendar.Time_Of (2026, 3, 8);
   After  : constant Time := Ada.Calendar.Time_Of (2026, 3, 9);
   --  Summer time starts in New York

begin
   Show (Time_Of (2025, 1, 1, 12, 30, 15, 0.25));
   Show (Time_Of (2025, 7, 1, 2, 30, 15));
   Show (Time_Of (2026, 3, 8, 6, 59, 59));
   Show (Time_Of (2026, 3, 8, 7, 0, 0));
   Show (Before);
   Show (After);
   Put_Line (Duration'Image (After - Before));
   Show (Value ("2026-11-01 04:30:00.75"));
   Show (Value ("2026-11-02 00:00:00", Time_Zone => -300));
   Put_Line (Boolean'Image
     (abs (Clock - Ada.Calendar.Time_Of
        (Ada.Calendar.Year (Clock), Ada.Calendar.Month (Clock),
         Ada.Calendar.Day (Clock), Ada.Calendar.Seconds (Clock))) < 5.0));
end Local_Times;
