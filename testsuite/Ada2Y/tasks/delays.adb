with Ada.Calendar; use Ada.Calendar;
with Ada.Real_Time;
with Ada.Text_IO; use Ada.Text_IO;
procedure Delays is
   --  "delay until", with both kinds of time
   use type Ada.Real_Time.Time;
   Start : constant Time := Clock;
   Mark  : constant Ada.Real_Time.Time := Ada.Real_Time.Clock;

   protected Never is
      entry Opens;
   end Never;
   protected body Never is
      entry Opens when False is
      begin
         null;
      end Opens;
   end Never;
begin
   delay until Start + 0.05;
   Put_Line (Boolean'Image (Clock - Start >= 0.05));
   delay until Mark + Ada.Real_Time.Milliseconds (100);
   Put_Line
     (Boolean'Image
        (Ada.Real_Time.Clock >= Mark + Ada.Real_Time.Milliseconds (100)));
   select
      Never.Opens;
      Put_Line ("wrong");
   or
      delay until Clock + 0.02;
      Put_Line ("timed out");
   end select;
end Delays;
