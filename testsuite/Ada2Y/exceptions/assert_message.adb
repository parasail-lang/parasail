with Ada.Text_IO; use Ada.Text_IO; with Ada.Assertions; with Ada.Exceptions; use Ada.Exceptions;
procedure Assert_Message is
   function M return String is begin Put_Line ("message"); return "m1"; end M;
   X : Integer := 3;
begin
   pragma Assert (X = 3, M);
   begin
      pragma Assert (X = 4, M & X'Image);
      Put_Line ("bad");
   exception when E : Ada.Assertions.Assertion_Error => Put_Line (Exception_Message (E));
   end;
end Assert_Message;
