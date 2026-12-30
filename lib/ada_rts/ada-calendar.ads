--  Ada.Calendar (RM 9.6)

package Ada.Calendar
  with Nonblocking, Global => in out synchronized
is

   type Time is private;

   subtype Year_Number  is Integer range 1901 .. 2399;
   subtype Month_Number is Integer range 1 .. 12;
   subtype Day_Number   is Integer range 1 .. 31;
   subtype Day_Duration is Duration range 0.0 .. 86_400.0;

   function Clock return Time;

   function Year    (Date : Time) return Year_Number;
   function Month   (Date : Time) return Month_Number;
   function Day     (Date : Time) return Day_Number;
   function Seconds (Date : Time) return Day_Duration;

   procedure Split
     (Date    : in Time;
      Year    : out Year_Number;
      Month   : out Month_Number;
      Day     : out Day_Number;
      Seconds : out Day_Duration);

   function Time_Of
     (Year    : Year_Number;
      Month   : Month_Number;
      Day     : Day_Number;
      Seconds : Day_Duration := 0.0) return Time;

   function "+" (Left : Time; Right : Duration) return Time;
   function "+" (Left : Duration; Right : Time) return Time;
   function "-" (Left : Time; Right : Duration) return Time;
   function "-" (Left : Time; Right : Time) return Duration;

   function "<" (Left, Right : Time) return Boolean;
   function "<=" (Left, Right : Time) return Boolean;
   function ">" (Left, Right : Time) return Boolean;
   function ">=" (Left, Right : Time) return Boolean;

   Time_Error : exception;

   --  Used for "delay until" (see Until_Call in the semantic phase):
   function Until_Time (Date : Time) return Duration
     with Global => null;

   --  Used by Ada.Directories, which is not a child:
   function Time_Of_Nanos (Nanos : Integer) return Time
     with Global => null;
   --  Return the time with the given UTC, in nanoseconds since the start of
   --  2150

private

   type Time is range Integer'First .. Integer'Last;
   --  UTC in nanoseconds since the start of 2150, without leap seconds

   --  The rest is also for the bodies of the children

   Nanos_Per_Day    : constant := 86_400 * 10 ** 9;
   Nanos_Per_Minute : constant := 60 * 10 ** 9;

   Days_Before_2150 : constant := 784_906;
   --  Counted from the start of year 1, which was a Monday

   function Days_Before_Year (Year : Integer) return Integer;
   --  Return the number of days from the start of 2150

   function To_Nanos (D : Duration) return Integer;
   function From_Nanos (Nanos : Integer) return Duration;

   function Zone_Offset (Date : Time) return Integer;
   --  Return the difference in minutes between the time zone of this package,
   --  which is that of the host, and UTC, or 0 if it is not known

   function In_Range (Nanos : Integer) return Time;
   --  Return the time, or raise Time_Error if its year, in either of these two
   --  time zones, is not a Year_Number

   function Nanos_Of
     (Year, Month, Day : Integer; Nanos_In_Day : Integer) return Integer;
   --  Return the nanoseconds since the start of 2150, in the time zone of the
   --  parameters, or raise Time_Error if there is no such date

   procedure Split_Nanos
     (Nanos : Integer; Year, Month, Day, Nanos_In_Day : out Integer);
   --  This is the opposite.  Raise Time_Error if Year is not a Year_Number.

end Ada.Calendar;
