--  Overloaded operations that are visible because of use clauses

with Ada.Text_IO;
use Ada.Text_IO;
procedure Used is
   type FX is delta 0.5 range -10.0 .. 10.0;
   package IO is new Integer_IO (Integer);
   package H is new Fixed_IO (FX);
   use H;
   X : FX := 2.0;
   Y : FX := 4.0;
begin
   Put_Line (Boolean'Image (X in FX));
   Put_Line (H.Default_Fore'Image & H.Default_Aft'Image &
     H.Default_Exp'Image & IO.Default_Width'Image & IO.Default_Base'Image);
   begin
      Put (X, 7, 5, 3);
   exception
      when Constraint_Error =>
         Put_Line ("CE");
   end;
   H.Put (X, 7, 5, 3);
   Put_Line (Boolean'Image (X in FX));
   Put (X);
end Used;
