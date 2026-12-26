--  Slices as parameters of mode out and in out

with Ada.Text_IO;
use Ada.Text_IO;
procedure Slices is
   S : String (1 .. 8) := "abcdefgh";
   package IO is new Integer_IO (Integer);
   type R is record
      T : String (1 .. 5) := ".....";
   end record;
   Q : R;
   L : Natural := 2;
   procedure Up (X : in out String) is
   begin
      for I in X'Range loop
         X (I) := Character'Val (Character'Pos (X (I)) - 32);
      end loop;
      Put_Line (X & X'First'Image);
   end Up;
begin
   Up (S (3 .. 5));
   Put_Line (S);
   IO.Put (S (1 .. 2), 7);
   Put_Line (S);
   Up (X => S (L + 4 .. 8));
   Put_Line (S);
   IO.Put (To => Q.T (2 .. 4), Item => 12);
   Put_Line (Q.T);
end Slices;
