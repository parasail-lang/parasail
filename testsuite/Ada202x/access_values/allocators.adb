with Ada.Text_IO; use Ada.Text_IO;
procedure Allocators is
   type R is record Low, High : Character; end record;
   type Q is record Low, High : Integer; end record;
   type A is array (Positive range <>) of R;
   type B is array (Positive range <>) of Q;
   X : A (1 .. 5); Y : B (1 .. 5); I : Integer := 2;
begin
   Y (I).Low := 3;
   X (I).Low := 'a'; X (I).High := 'b';
   Put_Line (X (I).Low & X (2).High & Integer'Image (Y (2).Low));
end Allocators;
