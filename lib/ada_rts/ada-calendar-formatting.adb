package body Ada.Calendar.Formatting is

   --  Leap seconds are not supported, RM 9.6.1 (89/2)

   Nanos_Per_Second : constant := 10 ** 9;

   function Nanos_In
     (Date : Time; Zone : Time_Zones.Time_Offset) return Integer is
     (Integer (Date) + Integer (Zone) * Nanos_Per_Minute);
   --  Return the nanoseconds since the start of 2150 in the given time zone

   function Seconds_In
     (Date : Time; Zone : Time_Zones.Time_Offset) return Integer is
     (Nanos_In (Date, Zone) mod Nanos_Per_Day / Nanos_Per_Second);
   --  Return the whole seconds since the start of the day

   function Day_Of_Week (Nanos : Integer) return Day_Name is
     (Day_Name'Val
        (((Nanos - Nanos mod Nanos_Per_Day) / Nanos_Per_Day
          + Days_Before_2150) mod 7));

   function Day_Of_Week (Date : Time) return Day_Name is
     (Day_Of_Week
        (Integer (Date) + Zone_Offset (Date) * Nanos_Per_Minute));

   function Day_Of_Week
     (Date : Time; Time_Zone : Time_Zones.Time_Offset) return Day_Name is
     (Day_Of_Week (Nanos_In (Date, Time_Zone)));

   type Date_Part is (Year_Part, Month_Part, Day_Part);

   function Part
     (Date : Time; Zone : Time_Zones.Time_Offset; Which : Date_Part)
     return Integer
   is
      Year, Month, Day, Nanos_In_Day : Integer;
   begin
      Split_Nanos (Nanos_In (Date, Zone), Year, Month, Day, Nanos_In_Day);
      return
        (case Which is
            when Year_Part  => Year,
            when Month_Part => Month,
            when Day_Part   => Day);
   end Part;

   function Year
     (Date : Time; Time_Zone : Time_Zones.Time_Offset := 0)
     return Year_Number is
     (Part (Date, Time_Zone, Year_Part));

   function Month
     (Date : Time; Time_Zone : Time_Zones.Time_Offset := 0)
     return Month_Number is
     (Part (Date, Time_Zone, Month_Part));

   function Day
     (Date : Time; Time_Zone : Time_Zones.Time_Offset := 0)
     return Day_Number is
     (Part (Date, Time_Zone, Day_Part));

   function Seconds_Of
     (Date : Time; Time_Zone : Time_Zones.Time_Offset := 0)
     return Day_Duration is
     (From_Nanos (Nanos_In (Date, Time_Zone) mod Nanos_Per_Day));

   function Hour
     (Date : Time; Time_Zone : Time_Zones.Time_Offset := 0)
     return Hour_Number is
     (Seconds_In (Date, Time_Zone) / 3600);

   function Minute
     (Date : Time; Time_Zone : Time_Zones.Time_Offset := 0)
     return Minute_Number is
     (Seconds_In (Date, Time_Zone) / 60 mod 60);

   function Second (Date : Time) return Second_Number is
     (Seconds_In (Date, 0) mod 60);

   function Sub_Second (Date : Time) return Second_Duration is
     (From_Nanos (Integer (Date) mod Nanos_Per_Second));

   function Seconds_Of
     (Hour       : Hour_Number;
      Minute     : Minute_Number;
      Second     : Second_Number := 0;
      Sub_Second : Second_Duration := 0.0) return Day_Duration is
     (Duration (Hour * 3600 + Minute * 60 + Second) + Sub_Second);

   procedure Split
     (Seconds    : in Day_Duration;
      Hour       : out Hour_Number;
      Minute     : out Minute_Number;
      Second     : out Second_Number;
      Sub_Second : out Second_Duration)
   is
      Nanos : constant Integer := To_Nanos (Seconds);
      Whole : constant Integer := Nanos / Nanos_Per_Second;
   begin
      if Nanos >= Nanos_Per_Day then
         raise Time_Error;
      end if;
      Hour := Whole / 3600;
      Minute := Whole / 60 mod 60;
      Second := Whole mod 60;
      Sub_Second := From_Nanos (Nanos mod Nanos_Per_Second);
   end Split;

   function Time_Of
     (Year        : Year_Number;
      Month       : Month_Number;
      Day         : Day_Number;
      Hour        : Hour_Number;
      Minute      : Minute_Number;
      Second      : Second_Number;
      Sub_Second  : Second_Duration := 0.0;
      Leap_Second : Boolean := False;
      Time_Zone   : Time_Zones.Time_Offset := 0) return Time is
     (Time_Of
        (Year, Month, Day, Seconds_Of (Hour, Minute, Second, Sub_Second),
         Leap_Second, Time_Zone));

   function Time_Of
     (Year        : Year_Number;
      Month       : Month_Number;
      Day         : Day_Number;
      Seconds     : Day_Duration := 0.0;
      Leap_Second : Boolean := False;
      Time_Zone   : Time_Zones.Time_Offset := 0) return Time is
   begin
      if Leap_Second then
         raise Time_Error;
      end if;
      return In_Range
        (Nanos_Of (Year, Month, Day, To_Nanos (Seconds))
         - Integer (Time_Zone) * Nanos_Per_Minute);
   end Time_Of;

   procedure Split
     (Date        : in Time;
      Year        : out Year_Number;
      Month       : out Month_Number;
      Day         : out Day_Number;
      Hour        : out Hour_Number;
      Minute      : out Minute_Number;
      Second      : out Second_Number;
      Sub_Second  : out Second_Duration;
      Leap_Second : out Boolean;
      Time_Zone   : in Time_Zones.Time_Offset := 0) is
   begin
      Split (Date, Year, Month, Day, Hour, Minute, Second, Sub_Second,
             Time_Zone);
      Leap_Second := False;
   end Split;

   procedure Split
     (Date       : in Time;
      Year       : out Year_Number;
      Month      : out Month_Number;
      Day        : out Day_Number;
      Hour       : out Hour_Number;
      Minute     : out Minute_Number;
      Second     : out Second_Number;
      Sub_Second : out Second_Duration;
      Time_Zone  : in Time_Zones.Time_Offset := 0)
   is
      Nanos_In_Day : Integer;
   begin
      Split_Nanos
        (Nanos_In (Date, Time_Zone), Year, Month, Day, Nanos_In_Day);
      Split (From_Nanos (Nanos_In_Day), Hour, Minute, Second, Sub_Second);
   end Split;

   procedure Split
     (Date        : in Time;
      Year        : out Year_Number;
      Month       : out Month_Number;
      Day         : out Day_Number;
      Seconds     : out Day_Duration;
      Leap_Second : out Boolean;
      Time_Zone   : in Time_Zones.Time_Offset := 0)
   is
      Nanos_In_Day : Integer;
   begin
      Split_Nanos
        (Nanos_In (Date, Time_Zone), Year, Month, Day, Nanos_In_Day);
      Seconds := From_Nanos (Nanos_In_Day);
      Leap_Second := False;
   end Split;

   --  Images

   function Digits_Of (N : Natural; Width : Positive := 2) return String is
   --  Return an image with at least Width digits
      Image  : constant String := N'Image;
      Length : constant Natural := Image'Length - 1;
   begin
      return (1 .. Width - Length => '0')
        & Image (Image'First + 1 .. Image'Last);
   end Digits_Of;

   function Time_Image (Nanos : Natural; Fraction : Boolean) return String is
      Whole : constant Natural := Nanos / Nanos_Per_Second;
   begin
      return Digits_Of (Whole / 3600) & ':' & Digits_Of (Whole / 60 mod 60)
        & ':' & Digits_Of (Whole mod 60)
        & (if Fraction
           then '.' & Digits_Of (Nanos mod Nanos_Per_Second / 10 ** 7)
           else "");
   end Time_Image;

   function Image
     (Date                  : Time;
      Include_Time_Fraction : Boolean := False;
      Time_Zone             : Time_Zones.Time_Offset := 0) return String
   is
      Year, Month, Day, Nanos_In_Day : Integer;
   begin
      Split_Nanos
        (Nanos_In (Date, Time_Zone), Year, Month, Day, Nanos_In_Day);
      return Digits_Of (Year, 4) & '-' & Digits_Of (Month) & '-'
        & Digits_Of (Day) & ' '
        & Time_Image (Nanos_In_Day, Include_Time_Fraction);
   end Image;

   function Image
     (Elapsed_Time          : Duration;
      Include_Time_Fraction : Boolean := False) return String is
     ((if Elapsed_Time < 0.0 then "-" else "")
      & Time_Image (abs To_Nanos (Elapsed_Time), Include_Time_Fraction));
   --  From 100 hours on, there are more than two digits for the hours

   function Number (S : String) return Natural is
   --  Return the value of S, which must consist of digits
      Result : Natural := 0;
   begin
      if S = "" or else (for some C of S => C not in '0' .. '9') then
         raise Constraint_Error with "not the image of a time";
      end if;
      for C of S loop
         Result := Result * 10 + Character'Pos (C) - Character'Pos ('0');
      end loop;
      return Result;
   end Number;

   function Time_Value (S : String; Hours : Positive := 2) return Natural is
   --  Return the nanoseconds for "HH:MM:SS" or "HH:MM:SS.FF", where HH has
   --  the given number of digits
      Colon : constant Positive := S'First + Hours;
      Point : constant Positive := Colon + 6;
      Minute : Minute_Number;
      Second : Second_Number;
   begin
      if S'Last not in Point - 1 | Point + 2
        or else S (Colon) /= ':' or else S (Colon + 3) /= ':'
        or else (S'Last > Point and then S (Point) /= '.')
      then
         raise Constraint_Error with "not the image of a time";
      end if;
      Minute := Number (S (Colon + 1 .. Colon + 2));
      Second := Number (S (Colon + 4 .. Colon + 5));
      return
        (Number (S (S'First .. Colon - 1)) * 3600 + Minute * 60 + Second)
          * Nanos_Per_Second
        + (if S'Last > Point
           then Number (S (Point + 1 .. Point + 2)) * 10 ** 7 else 0);
   end Time_Value;

   function Value
     (Date      : String;
      Time_Zone : Time_Zones.Time_Offset := 0) return Time
   is
      F : constant Positive := Date'First;
      Nanos : Natural;
      Year  : Year_Number;
      Month : Month_Number;
      Day   : Day_Number;
   begin
      if Date'Length < 19 or else Date (F + 4) /= '-'
        or else Date (F + 7) /= '-' or else Date (F + 10) /= ' '
      then
         raise Constraint_Error with "not the image of a time";
      end if;
      Year := Number (Date (F .. F + 3));
      Month := Number (Date (F + 5 .. F + 6));
      Day := Number (Date (F + 8 .. F + 9));
      Nanos := Time_Value (Date (F + 11 .. Date'Last));
      if Nanos >= Nanos_Per_Day then
         raise Constraint_Error with "the hour is out of range";
      end if;
      return In_Range
        (Nanos_Of (Year, Month, Day, Nanos)
         - Integer (Time_Zone) * Nanos_Per_Minute);
   exception
      when Time_Error =>
         raise Constraint_Error with "there is no such time";
   end Value;

   function Value (Elapsed_Time : String) return Duration is
      First : Positive := Elapsed_Time'First;
      Is_Negative : Boolean := False;
      Hours : Natural := 0;
   begin
      if Elapsed_Time /= "" and then Elapsed_Time (First) = '-' then
         Is_Negative := True;
         First := First + 1;
      end if;
      while First + Hours <= Elapsed_Time'Last
        and then Elapsed_Time (First + Hours) /= ':'
      loop
         Hours := Hours + 1;
      end loop;
      if Hours < 2 then
         raise Constraint_Error with "not the image of a duration";
      end if;
      return Result : Duration := From_Nanos
        (Time_Value (Elapsed_Time (First .. Elapsed_Time'Last), Hours))
      do
         if Is_Negative then
            Result := -Result;
         end if;
      end return;
   end Value;

end Ada.Calendar.Formatting;
