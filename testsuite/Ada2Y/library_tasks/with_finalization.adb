with Ada.Text_IO; use Ada.Text_IO;
with Logs, Alone;
procedure With_Finalization is
   function Read_Any (X : in out Logs.Root'Class) return Integer is
   begin
      return Logs.Read (X);
   end Read_Any;
begin
   Logs.H.N.Id := 5;
   Logs.H.C.Set (3);
   Put_Line (Read_Any (Logs.R)'Image);
   Put_Line (Read_Any (Logs.R)'Image);
   Put_Line ("main is done");
end With_Finalization;
