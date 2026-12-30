with Ada.Unchecked_Conversion;
with Host_IO;
package body Ada.Calendar is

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

   function Nanos_In is new Ada.Unchecked_Conversion (Duration, Integer);
   function Duration_Of is new Ada.Unchecked_Conversion (Integer, Duration);
   --  Duration'Small is a nanosecond, and both have 64 bits.  Type conversions
   --  would go through floating point and lose the last digits.

   function To_Nanos (D : Duration) return Integer is (Nanos_In (D));
   function From_Nanos (Nanos : Integer) return Duration is
     (Duration_Of (Nanos));

   function Zone_Offset (Date : Time) return Integer is
      Result : constant Integer := Host_IO.UTC_Offset (Integer (Date));
   begin
      return (if Result = Host_IO.Unknown_Offset then 0 else Result);
   end Zone_Offset;

   First_Nanos : constant Integer :=
     Days_Before_Year (Year_Number'First) * Nanos_Per_Day;
   Last_Nanos  : constant Integer :=
     Days_Before_Year (Year_Number'Last + 1) * Nanos_Per_Day - 1;
   --  The limits, whatever the time zone is

   function In_Range (Nanos : Integer) return Time is
      Local : Integer;
   begin
      if Nanos in First_Nanos + 2 * Nanos_Per_Day
        .. Last_Nanos - 2 * Nanos_Per_Day
      then
         return Time (Nanos);
      elsif Nanos in First_Nanos - 2 * Nanos_Per_Day
        .. Last_Nanos + 2 * Nanos_Per_Day
      then
         Local := Nanos + Zone_Offset (Time (Nanos)) * Nanos_Per_Minute;
         if Nanos in First_Nanos .. Last_Nanos
           or else Local in First_Nanos .. Last_Nanos
         then
            return Time (Nanos);
         end if;
      end if;
      raise Time_Error;
   end In_Range;

   function Nanos_Of
     (Year, Month, Day : Integer; Nanos_In_Day : Integer) return Integer
   is
      Days : Integer := Days_Before_Year (Year) + Day - 1;
   begin
      if Day > Days_In_Month (Year, Month) then
         raise Time_Error;
      end if;
      for M in 1 .. Month - 1 loop
         Days := Days + Days_In_Month (Year, M);
      end loop;
      return Days * Nanos_Per_Day + Nanos_In_Day;
   end Nanos_Of;

   procedure Split_Nanos
     (Nanos : Integer; Year, Month, Day, Nanos_In_Day : out Integer)
   is
      Rest : constant Integer := Nanos mod Nanos_Per_Day;
      Days : Integer := (Nanos - Rest) / Nanos_Per_Day;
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
      if Y not in Year_Number then
         raise Time_Error;
      end if;
      Days := Days - Days_Before_Year (Y);
      while Days >= Days_In_Month (Y, M) loop
         Days := Days - Days_In_Month (Y, M);
         M := M + 1;
      end loop;
      Year := Y;
      Month := M;
      Day := Days + 1;
      Nanos_In_Day := Rest;
   end Split_Nanos;

   function Local_Nanos (Date : Time) return Integer is
     (Integer (Date) + Zone_Offset (Date) * Nanos_Per_Minute);

   function Clock return Time is (Time (Host_IO.UTC_Clock));

   function Time_Of_Nanos (Nanos : Integer) return Time is (Time (Nanos));

   function Until_Time (Date : Time) return Duration is
      Nanos : constant Integer := Integer (Date) - Integer (Clock);
   begin
      return (if Nanos <= 0 then 0.0 else From_Nanos (Nanos));
   end Until_Time;

   procedure Split
     (Date    : in Time;
      Year    : out Year_Number;
      Month   : out Month_Number;
      Day     : out Day_Number;
      Seconds : out Day_Duration)
   is
      Nanos_In_Day : Integer;
   begin
      Split_Nanos (Local_Nanos (Date), Year, Month, Day, Nanos_In_Day);
      Seconds := From_Nanos (Nanos_In_Day);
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
     (From_Nanos (Local_Nanos (Date) mod Nanos_Per_Day));

   function Time_Of
     (Year    : Year_Number;
      Month   : Month_Number;
      Day     : Day_Number;
      Seconds : Day_Duration := 0.0) return Time
   is
      Local : constant Integer :=
        Nanos_Of (Year, Month, Day, To_Nanos (Seconds));
      Date  : constant Time := Time
        (Local - Zone_Offset (Time (Local)) * Nanos_Per_Minute);
   begin
      --  The offset might have changed between Local and Date.  A time that is
      --  skipped at the start of summer time is taken as winter time.
      return In_Range (Local - Zone_Offset (Date) * Nanos_Per_Minute);
   end Time_Of;

   function Sum (Left, Right : Integer) return Time is
   begin
      return In_Range (Left + Right);
   exception
      when Constraint_Error =>
         raise Time_Error;
   end Sum;

   function "+" (Left : Time; Right : Duration) return Time is
     (Sum (Integer (Left), To_Nanos (Right)));

   function "+" (Left : Duration; Right : Time) return Time is
     (Sum (Integer (Right), To_Nanos (Left)));

   function "-" (Left : Time; Right : Duration) return Time is
     (Sum (Integer (Left), -To_Nanos (Right)));

   function "-" (Left : Time; Right : Time) return Duration is
   begin
      return From_Nanos (Integer (Left) - Integer (Right));
   exception
      when Constraint_Error =>
         raise Time_Error;
         --  Duration has 64 bits, which is enough for 292 years
   end "-";

   function "<" (Left, Right : Time) return Boolean is
     (Integer (Left) < Integer (Right));
   function "<=" (Left, Right : Time) return Boolean is
     (Integer (Left) <= Integer (Right));
   function ">" (Left, Right : Time) return Boolean is
     (Integer (Left) > Integer (Right));
   function ">=" (Left, Right : Time) return Boolean is
     (Integer (Left) >= Integer (Right));

end Ada.Calendar;
