--  Checks of the index of an entry family

with Ada.Text_IO; use Ada.Text_IO;
procedure Indexes is
   type Color is (Red, Green, Blue);
   task T is entry E (1 .. 10); entry F (Character range 'a' .. 'c'); entry G (Green .. Blue); entry Q; end T;
   task body T is
   begin
      accept Q;
      begin
         select accept E (0); or delay 0.1; end select; Put_Line ("bad 1");
      exception when Constraint_Error => Put_Line ("ok 1"); end;
      begin
         select accept F ('d'); or delay 0.1; end select; Put_Line ("bad 2");
      exception when Constraint_Error => Put_Line ("ok 2"); end;
      begin
         select accept G (Red); or delay 0.1; end select; Put_Line ("bad 3");
      exception when Constraint_Error => Put_Line ("ok 3"); end;
      accept Q;
   end T;
begin
   begin select T.E (11); or delay 0.1; end select; Put_Line ("bad"); exception when Constraint_Error => Put_Line ("ok"); end;
   begin select T.F ('d'); or delay 0.1; end select; Put_Line ("bad"); exception when Constraint_Error => Put_Line ("ok"); end;
   begin select T.G (Red); or delay 0.1; end select; Put_Line ("bad"); exception when Constraint_Error => Put_Line ("ok"); end;
   T.Q;
   T.Q;
end Indexes;
