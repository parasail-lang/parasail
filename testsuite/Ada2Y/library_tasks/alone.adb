with Ada.Text_IO; with Logs;
package body Alone is
   task body Printer is
   begin
      delay 0.1;
      Logs.H.C.Set (77);
      Ada.Text_IO.Put_Line ("nobody refers to this task");
   end Printer;
end Alone;
