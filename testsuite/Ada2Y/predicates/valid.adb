with Ada.Text_IO; use Ada.Text_IO;
procedure Valid is
   subtype Even is Integer with Dynamic_Predicate => Even mod 2 = 0;
   type Color is (Red, Green, Blue);
   subtype Warm is Color range Red .. Green;
   subtype Primary is Color with Static_Predicate => Primary in Red | Blue;
   type R is record E : Even := 2; C : Warm := Red; end record;
   type A is array (1 .. 2) of Primary;
   type Percent is delta 0.5 range 0.0 .. 100.0;
   E : Even := 4; C : Color := Blue; W : Warm := Green; P : Primary := Blue; X : R; Y : A := (Red, Blue);
   F : Float := 1.0; B : Boolean := True; Q : Percent := 50.0; N : Natural := 0;
   generic type T is private; package G is end G;
begin
   Put_Line (E'Valid'Image & C'Valid'Image & W'Valid'Image & P'Valid'Image & X.E'Valid'Image & X.C'Valid'Image & Y (2)'Valid'Image);
   Put_Line (F'Valid'Image & B'Valid'Image & Q'Valid'Image & N'Valid'Image);
   if E'Valid and then not (not C'Valid) then Put_Line ("ok"); end if;
end Valid;
