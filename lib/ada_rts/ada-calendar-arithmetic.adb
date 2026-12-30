package body Ada.Calendar.Arithmetic is

   --  A difference of more than 292 years in nanoseconds would overflow, so
   --  deal with the days separately

   function Rest_Of (Date : Time) return Integer is
     (Integer (Date) mod Nanos_Per_Day);

   function Days_Of (Date : Time) return Integer is
     ((Integer (Date) - Rest_Of (Date)) / Nanos_Per_Day);

   procedure Difference
     (Left, Right  : in Time;
      Days         : out Day_Count;
      Seconds      : out Duration;
      Leap_Seconds : out Leap_Seconds_Count)
   is
      Num_Days : Integer := Days_Of (Left) - Days_Of (Right);
      Nanos    : Integer := Rest_Of (Left) - Rest_Of (Right);
   begin
      --  Both must have the same sign
      if Num_Days > 0 and then Nanos < 0 then
         Num_Days := Num_Days - 1;
         Nanos := Nanos + Nanos_Per_Day;
      elsif Num_Days < 0 and then Nanos > 0 then
         Num_Days := Num_Days + 1;
         Nanos := Nanos - Nanos_Per_Day;
      end if;
      Days := Day_Count (Num_Days);
      Seconds := From_Nanos (Nanos);
      Leap_Seconds := 0;
      --  They are not supported
   end Difference;

   function Add (Left : Time; Right : Integer) return Time is
      Days : constant Integer := Days_Of (Left) + Right;
   begin
      if Days not in Days_Before_Year (Year_Number'First) - 1
        .. Days_Before_Year (Year_Number'Last + 1)
      then
         raise Time_Error;
      end if;
      return In_Range (Days * Nanos_Per_Day + Rest_Of (Left));
   end Add;

   function "+" (Left : Time; Right : Day_Count) return Time is
     (Add (Left, Integer (Right)));

   function "+" (Left : Day_Count; Right : Time) return Time is
     (Add (Right, Integer (Left)));

   function "-" (Left : Time; Right : Day_Count) return Time is
     (Add (Left, -Integer (Right)));

   function "-" (Left, Right : Time) return Day_Count is
      Days         : Day_Count;
      Seconds      : Duration;
      Leap_Seconds : Leap_Seconds_Count;
   begin
      Difference (Left, Right, Days, Seconds, Leap_Seconds);
      return Days;
   end "-";

end Ada.Calendar.Arithmetic;
