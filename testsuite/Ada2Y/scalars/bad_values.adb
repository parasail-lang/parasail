--  The attribute Value raises Constraint_Error for a bad string

with Ada.Text_IO; use Ada.Text_IO;
procedure R6x is
   type D is (A, B); X : D; subtype S is Integer range 1 .. 10; Y : S; type F is digits 6; type M is mod 8; type N is new Integer; type R is range 1 .. 5;
begin
   begin X := D'Value ("q"); Put_Line ("bad" & X'Image); exception when Constraint_Error => Put_Line ("ok"); end;
   begin Y := S'Value ("q"); Put_Line ("bad" & Y'Image); exception when Constraint_Error => Put_Line ("ok"); end;
   begin Put_Line ("bad" & N'Value ("q")'Image); exception when Constraint_Error => Put_Line ("ok"); end;
   begin Put_Line ("bad" & R'Value ("q")'Image); exception when Constraint_Error => Put_Line ("ok"); end;
   begin Put_Line ("bad" & M'Value ("q")'Image); exception when Constraint_Error => Put_Line ("ok"); end;
   begin Put_Line ("bad" & F'Value ("q")'Image); exception when Constraint_Error => Put_Line ("ok"); end;
end R6x;
