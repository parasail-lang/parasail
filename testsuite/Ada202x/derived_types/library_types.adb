with Ada.Text_IO; use Ada.Text_IO; with Numbers;
procedure library_types is
   X : Numbers.D := 7;
   Y : Numbers.E := 8;
   Z : Numbers.F := 9;
   A : Numbers.R;
   B : Numbers.S;
   C : Numbers.T;
begin
   X := Numbers.Twice (X); Y := Numbers.Twice (Y); Z := Numbers.Twice (Z);
   Put_Line (X'Image & Y'Image & Z'Image);
   X := Numbers.Mix (Y, X); Put_Line (X'Image);
   A.A := 3; C.A := 6;
   Put_Line (Integer'Image (Numbers.Get (B)) & Integer'Image (Numbers.Get (C))
     & Integer'Image (Numbers.Both (B, A)));
end library_types;
