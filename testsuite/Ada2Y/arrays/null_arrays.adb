with Ada.Text_IO; use Ada.Text_IO;
--  Arrays without components, for which the bounds come from the target
procedure Null_Arrays is
   type Text is array (Integer range <>) of Character;
   type Matrix is array (Integer range <>, Integer range <>) of Integer;
   type Other is array (Integer range <>, Integer range <>) of Integer;
   subtype None is Text (13 .. 12);
   type Rec is record
      A : None := "";
   end record;

   X : Text (11 .. 15);
   R : Rec;
   M : Matrix (11 .. 20, 2 .. 3) := (others => (others => 1));

   procedure Show (Y : Other) is
   begin
      Put_Line (Y'First (2)'Image & Y'Last (2)'Image);
   end Show;

   procedure Show (Y : None) is
   begin
      Put_Line (Y'Length'Image);
   end Show;
begin
   X := "QUINC";
   X (13 .. 12) := "";
   X (12 .. 11) := X (15 .. 14);
   Put_Line (String (X));
   Put_Line (Boolean'Image (X (13 .. 12) = X (15 .. 14)));
   Show (Other (M));
   Show (R.A);
   Show (None'(""));
   R.A := "";
   R := (A => "");
   Put_Line (R.A'Length'Image);
end Null_Arrays;
