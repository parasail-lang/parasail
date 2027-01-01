with Ada.Text_IO; use Ada.Text_IO;
procedure Replaced_Objects is
   type Arr is array (1 .. 3) of Integer;
   type Rec is record
      C : Integer := 1;
      A : Arr := (1, 2, 3);
   end record;
   type Mat is array (1 .. 2) of Rec;
   R : Rec;
   M : Mat;
   A : Arr := (1, 2, 3);
   S : String := "abc";
begin
   declare
      X : Integer renames R.C;
      Y : Integer renames A (2);
      Z : Integer renames M (2).A (3);
      T : Arr renames R.A;
      U : Character renames S (2);
   begin
      R := (C => 50, A => (4, 5, 6));
      A := (10, 20, 30);
      M := (1 => R, 2 => R);
      S := "xyz";
      Put_Line (X'Image & Y'Image & Z'Image & T (2)'Image & U);
      R := M (1);
      M (2).A := A;
      Put_Line (X'Image & Y'Image & Z'Image & T (2)'Image & U);
      X := 9;
      Y := 8;
      Z := 7;
      T (1) := 6;
      U := '!';
      Put_Line (R.C'Image & A (2)'Image & M (2).A (3)'Image
        & R.A (1)'Image & S);
   end;
end Replaced_Objects;
