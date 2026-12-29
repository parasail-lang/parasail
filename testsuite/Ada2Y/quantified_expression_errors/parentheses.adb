with Ada.Containers.Vectors;
procedure Parentheses is
   package V is new Ada.Containers.Vectors (Positive, Integer);
   X : V.Vector;
   B : Boolean := True;
   function Both (Left, Right : Boolean) return Boolean is (Left and Right);
   type Pair is array (1 .. 2) of Boolean;
   P : Pair;
begin
   B := (if B then for some E of X => E = 1);  --  Error
   B := (if B then False else if B then True);  --  Error
   B := (for all E of X => for some F of X => E = F);  --  Error
   B := (for all E of X => if E > 0 then B);  --  Error
   B := (declare C : constant Boolean := B; begin for all E of X => C);  --  Error
   B := Both (for all E of X => E = 1, B);  --  Error
   B := Both (B, for all E of X => E = 1);  --  Error
   B := Both (Left => B, Right => if B then B);  --  Error
   P := (B, declare C : constant Boolean := B; begin C);  --  Error
   pragma Assert (Check => for all E of X => E = 1);  --  Error
   pragma Assert (for all E of X => E = 1, "not all");  --  Error
end Parentheses;
