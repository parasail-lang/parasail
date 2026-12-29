with Ada.Containers.Vectors;
procedure Types is
   type Switch is new Boolean;
   package V is new Ada.Containers.Vectors (Positive, Integer);
   X : V.Vector;
   A : array (1 .. 2, 1 .. 2) of Integer := ((1, 2), (3, 4));
   S : array (1 .. 3) of Switch := (others => True);
   B : Boolean;
   I : Integer;
   W : Switch;
begin
   B := (for all E of X => E);  --  Error
   B := (for some C in X.Iterate => X (C) + 1);  --  Error
   B := (for all E of A => E);  --  Error
   I := (for all E of X => E > 0);  --  Error
   W := (for all E of X => E > 0);  --  Error
   W := (for all I in 1 .. 3 => I = 2);  --  Error
   W := (for all E of S => E);  --  OK
   B := (for all E of X => E > 0) and E = 3;  --  Error
   B := (for all E of X => X.Is_Empty and then F (E));  --  Error
end Types;
