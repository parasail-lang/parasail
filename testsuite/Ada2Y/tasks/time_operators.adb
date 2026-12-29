--  The operators of Ada.Real_Time and Ada.Calendar are declared there
with Ada.Text_IO; use Ada.Text_IO; with Ada.Real_Time; use Ada.Real_Time; with Ada.Calendar;
procedure Time_Operators is
   function "<" (L, R : Time_Span) return Boolean renames Ada.Real_Time."<";
   function ">" (L, R : Ada.Calendar.Time) return Boolean renames Ada.Calendar.">";
   A : constant Time := Clock;
   B : constant Time := A + Milliseconds (5);
   C : constant Ada.Calendar.Time := Ada.Calendar.Clock;
   use type Ada.Calendar.Time;
begin
   Put_Line (Boolean'Image (A < B) & Boolean'Image (B <= A) & Boolean'Image (Milliseconds (5) < Seconds (1)));
   Put_Line (Integer'Image ((abs (-Milliseconds (5)) + Milliseconds (1) - Seconds (1)) / Milliseconds (1)));
   Put_Line (Boolean'Image (C > C) & Boolean'Image (C <= C + 1.0) & Boolean'Image (A /= B) & Boolean'Image (A = A));
   if Time_Span_Zero < Tick then Put_Line ("ok"); end if;
end Time_Operators;
