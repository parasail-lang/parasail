package body Ada.Real_Time is

   function Now return Integer
     with Import, External_Name => "#task_clock";

   function Clock return Time is (Time (Now));

   function "+" (Left : Time; Right : Time_Span) return Time is
     (Time (Integer (Left) + Integer (Right)));
   function "+" (Left : Time_Span; Right : Time) return Time is
     (Time (Integer (Left) + Integer (Right)));
   function "-" (Left : Time; Right : Time_Span) return Time is
     (Time (Integer (Left) - Integer (Right)));
   function "-" (Left : Time; Right : Time) return Time_Span is
     (Time_Span (Integer (Left) - Integer (Right)));

   function "<" (Left, Right : Time) return Boolean is
     (Integer (Left) < Integer (Right));
   function "<=" (Left, Right : Time) return Boolean is
     (Integer (Left) <= Integer (Right));
   function ">" (Left, Right : Time) return Boolean is
     (Integer (Left) > Integer (Right));
   function ">=" (Left, Right : Time) return Boolean is
     (Integer (Left) >= Integer (Right));

   function "+" (Left, Right : Time_Span) return Time_Span is
     (Time_Span (Integer (Left) + Integer (Right)));
   function "-" (Left, Right : Time_Span) return Time_Span is
     (Time_Span (Integer (Left) - Integer (Right)));
   function "-" (Right : Time_Span) return Time_Span is
     (Time_Span (-Integer (Right)));
   function "abs" (Right : Time_Span) return Time_Span is
     (Time_Span (abs Integer (Right)));
   function "*" (Left : Time_Span; Right : Integer) return Time_Span is
     (Time_Span (Integer (Left) * Right));
   function "*" (Left : Integer; Right : Time_Span) return Time_Span is
     (Time_Span (Left * Integer (Right)));
   function "/" (Left, Right : Time_Span) return Integer is
     (Integer (Left) / Integer (Right));
   function "/" (Left : Time_Span; Right : Integer) return Time_Span is
     (Time_Span (Integer (Left) / Right));

   function "<" (Left, Right : Time_Span) return Boolean is
     (Integer (Left) < Integer (Right));
   function "<=" (Left, Right : Time_Span) return Boolean is
     (Integer (Left) <= Integer (Right));
   function ">" (Left, Right : Time_Span) return Boolean is
     (Integer (Left) > Integer (Right));
   function ">=" (Left, Right : Time_Span) return Boolean is
     (Integer (Left) >= Integer (Right));

   function To_Duration (TS : Time_Span) return Duration is
     (Duration (Integer (TS) / 10 ** 9)
        + Duration (Integer (TS) rem 10 ** 9) / 1_000_000_000);

   function To_Time_Span (D : Duration) return Time_Span is
      Whole : constant Integer := Integer (D);
   begin
      return Time_Span
        (Whole * 10 ** 9
           + Integer ((D - Duration (Whole)) * 1_000_000_000));
   end To_Time_Span;

   function Nanoseconds  (NS : Integer) return Time_Span is (Time_Span (NS));
   function Microseconds (US : Integer) return Time_Span is
     (Time_Span (Integer'(US * 1_000)));
   function Milliseconds (MS : Integer) return Time_Span is
     (Time_Span (Integer'(MS * 1_000_000)));
   function Seconds (S : Integer) return Time_Span is
     (Time_Span (Integer'(S * 1_000_000_000)));
   function Minutes (M : Integer) return Time_Span is
     (Time_Span (Integer'(M * 60_000_000_000)));

   procedure Split
     (T : in Time; SC : out Seconds_Count; TS : out Time_Span) is
      Nanos : constant Integer := Integer (T);
   begin
      TS := Time_Span (Nanos mod 10 ** 9);
      SC := Seconds_Count ((Nanos - Nanos mod 10 ** 9) / 10 ** 9);
   end Split;

   function Time_Of (SC : Seconds_Count; TS : Time_Span) return Time is
     (Time (Integer (SC) * 10 ** 9 + Integer (TS)));

   function Until_Time (Date : Time) return Duration is
      Nanos : constant Integer := Integer (Date) - Now;
   begin
      return (if Nanos <= 0 then 0.0 else To_Duration (Time_Span (Nanos)));
   end Until_Time;

end Ada.Real_Time;
