with Ada.Text_IO; use Ada.Text_IO;
with Tank.Gauge.Alarm;
procedure Children is
begin
   Put_Line (Tank.Gauge.Show'Image & Tank.Gauge.Used'Image);
   Put_Line (Tank.Gauge.Alarm.Is_Low'Image);
   Tank.Gauge.Fill (15);
   Put_Line (Tank.Gauge.Show'Image & Tank.Gauge.Used'Image);
   Put_Line (Tank.Gauge.Alarm.Is_Low'Image);
end Children;
