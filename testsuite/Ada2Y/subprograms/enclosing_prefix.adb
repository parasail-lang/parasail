--  The prefix of an expanded name can be an enclosing subprogram, RM 4.1.3 (4).
--  The constraint and the default value of the type it names are used.
with Ada.Text_IO; use Ada.Text_IO;
procedure Enclosing_Prefix is
   type Mark is record N : Integer := 7; end record;
   subtype Small is Integer range 1 .. 3;
   package Q is
      type Mark is record M : Integer := 8; end record;
      type View is record S : Enclosing_Prefix.Mark; end record;
      V : View;
   end Q;
   X : Enclosing_Prefix.Mark;
   Y : Enclosing_Prefix.Small := 1;
begin
   Put_Line (Q.V.S.N'Image);
   Put_Line (X.N'Image);
   begin Y := Y + 5; Put_Line ("no check" & Y'Image); exception when Constraint_Error => Put_Line ("CE"); end;
   Put_Line (Integer'Image (Enclosing_Prefix.Small'Last));
   declare
      procedure Inner is type R is record N : Integer := 9; end record; Z : Inner.R; begin Put_Line (Z.N'Image); end;
   begin Inner; end;
end Enclosing_Prefix;
