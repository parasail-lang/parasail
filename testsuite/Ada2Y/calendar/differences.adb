--  Times that are far apart, and exact differences.  With GNAT 16 the days
--  are one less, and the seconds 86399.25, since it rounds the seconds.
with Ada.Calendar.Arithmetic; use Ada.Calendar, Ada.Calendar.Arithmetic;
with Ada.Calendar.Formatting; use Ada.Calendar.Formatting;
with Ada.Real_Time;
with Ada.Text_IO; use Ada.Text_IO;
procedure Differences is
   First : constant Time := Time_Of (1901, 1, 5, 0.0, Time_Zone => 0);
   Last  : constant Time := Time_Of (2399, 12, 25, 0.25, Time_Zone => 0);
   Large : constant Duration := Duration'Last;
   Days    : Day_Count;
   Seconds : Duration;
   Leap    : Leap_Seconds_Count;
   D       : Duration;

   procedure Try (Which : Positive) is
   begin
      case Which is
         when 1 => D := Last - First;
         when 2 => D := First - Last;
         when 3 => D := (First + Large) - First;
         when 4 => D := Last - (Last - Large);
         when 5 => D := (Last + Large) - Last;
         when 6 => D := (First - Large) - First;
         when others => D := (First + 0.000_000_001) - First;
      end case;
      Put_Line (Which'Image & (if D = Large then " Large" else D'Image));
   exception
      when Time_Error => Put_Line (Which'Image & " Time_Error");
   end Try;

begin
   Difference (Last, First, Days, Seconds, Leap);
   Put_Line (Days'Image & Seconds'Image & Boolean'Image
     (First + Days / 2 + (Days - Days / 2) + Seconds = Last));
   Difference (First, Last, Days, Seconds, Leap);
   Put_Line (Days'Image & Seconds'Image & Boolean'Image
     (Last + Days / 2 + (Days - Days / 2) + Seconds = First));
   for I in 1 .. 7 loop
      Try (I);
   end loop;

   D := 8_123_456.123_456_789;
   Put_Line (Boolean'Image
     (Ada.Real_Time.To_Duration (Ada.Real_Time.To_Time_Span (D)) = D));
   Put_Line (Image (Duration'(100 * 3600.0 - 0.5), True) & " "
     & Image (Duration'(-62.25), True));
end Differences;
