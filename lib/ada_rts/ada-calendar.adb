with Host_IO;
package body Ada.Calendar is

   Nanos_Per_Day : constant := 86_400 * 10 ** 9;

   Days_Before_2150 : constant := 784_906;
   --  Counted from the start of year 1

   Num_Days : constant := 146_097;
   --  In 400 years

   function Leap (Year : Integer) return Boolean is
     (Year mod 4 = 0 and then (Year mod 100 /= 0 or else Year mod 400 = 0));

   function Days_In_Month (Year, Month : Integer) return Integer is
     (case Month is
         when 2 => (if Leap (Year) then 29 else 28),
         when 4 | 6 | 9 | 11 => 30,
         when others => 31);

   function Days_Before_Year (Year : Integer) return Integer is
      Y : constant Integer := Year - 1;
   begin
      return Y * 365 + Y / 4 - Y / 100 + Y / 400 - Days_Before_2150;
   end Days_Before_Year;

   function Nanos (D : Duration) return Integer is
      Whole : constant Integer := Integer (D);
      --  D * 10 ** 9 might overflow, so do the fraction on its own
   begin
      return Whole * 10 ** 9
        + Integer ((D - Duration (Whole)) * 1_000_000_000);
   end Nanos;

   function To_Duration (Nanos : Integer) return Duration is
     (Duration (Nanos / 10 ** 9)
        + Duration (Nanos rem 10 ** 9) / 1_000_000_000);

   function In_Range (Nanos : Integer) return Time is
   --  Return the time, or raise Time_Error if its year is not a Year_Number
   begin
      if Nanos < Days_Before_Year (Year_Number'First) * Nanos_Per_Day
        or else
          Nanos >= Days_Before_Year (Year_Number'Last + 1) * Nanos_Per_Day
      then
         raise Time_Error;
      end if;
      return Time (Nanos);
   end In_Range;

   function Clock return Time is (Time (Host_IO.Local_Clock));

   function Until_Time (Date : Time) return Duration is
      Nanos : constant Integer := Integer (Date) - Integer (Clock);
   begin
      return (if Nanos <= 0 then 0.0 else To_Duration (Nanos));
   end Until_Time;

   procedure Split
     (Date    : in Time;
      Year    : out Year_Number;
      Month   : out Month_Number;
      Day     : out Day_Number;
      Seconds : out Day_Duration)
   is
      Nanos_In_Day : constant Integer := Integer (Date) mod Nanos_Per_Day;
      Days : Integer := (Integer (Date) - Nanos_In_Day) / Nanos_Per_Day;
      Y : Integer := 2150 + Days * 400 / Num_Days;
      M : Integer := 1;
   begin
      --  Y might be one too large or too small
      while Days_Before_Year (Y) > Days loop
         Y := Y - 1;
      end loop;
      while Days_Before_Year (Y + 1) <= Days loop
         Y := Y + 1;
      end loop;
      Days := Days - Days_Before_Year (Y);
      while Days >= Days_In_Month (Y, M) loop
         Days := Days - Days_In_Month (Y, M);
         M := M + 1;
      end loop;
      Year := Y;
      Month := M;
      Day := Days + 1;
      Seconds := To_Duration (Nanos_In_Day);
   end Split;

   function Year (Date : Time) return Year_Number is
      Y : Year_Number; M : Month_Number; D : Day_Number; S : Day_Duration;
   begin
      Split (Date, Y, M, D, S);
      return Y;
   end Year;

   function Month (Date : Time) return Month_Number is
      Y : Year_Number; M : Month_Number; D : Day_Number; S : Day_Duration;
   begin
      Split (Date, Y, M, D, S);
      return M;
   end Month;

   function Day (Date : Time) return Day_Number is
      Y : Year_Number; M : Month_Number; D : Day_Number; S : Day_Duration;
   begin
      Split (Date, Y, M, D, S);
      return D;
   end Day;

   function Seconds (Date : Time) return Day_Duration is
     (To_Duration (Integer (Date) mod Nanos_Per_Day));

   function Time_Of
     (Year    : Year_Number;
      Month   : Month_Number;
      Day     : Day_Number;
      Seconds : Day_Duration := 0.0) return Time
   is
      Days : Integer := Days_Before_Year (Year) + Day - 1;
   begin
      if Day > Days_In_Month (Year, Month) then
         raise Time_Error;
      end if;
      for M in 1 .. Month - 1 loop
         Days := Days + Days_In_Month (Year, M);
      end loop;
      return In_Range (Days * Nanos_Per_Day + Nanos (Seconds));
   end Time_Of;

   function "+" (Left : Time; Right : Duration) return Time is
     (In_Range (Integer (Left) + Nanos (Right)));

   function "+" (Left : Duration; Right : Time) return Time is
     (In_Range (Nanos (Left) + Integer (Right)));

   function "-" (Left : Time; Right : Duration) return Time is
     (In_Range (Integer (Left) - Nanos (Right)));

   function "-" (Left : Time; Right : Time) return Duration is
     (To_Duration (Integer (Left) - Integer (Right)));

   function "<" (Left, Right : Time) return Boolean is
     (Integer (Left) < Integer (Right));
   function "<=" (Left, Right : Time) return Boolean is
     (Integer (Left) <= Integer (Right));
   function ">" (Left, Right : Time) return Boolean is
     (Integer (Left) > Integer (Right));
   function ">=" (Left, Right : Time) return Boolean is
     (Integer (Left) >= Integer (Right));

end Ada.Calendar;
