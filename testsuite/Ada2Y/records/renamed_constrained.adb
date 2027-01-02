with Ada.Text_IO; use Ada.Text_IO;
--  The constraint of an object also holds for a renaming of it, and for a
--  generic formal object, though their subtype has none (8.5.1, 12.4, 5.2)
procedure Renamed_Constrained is
   type Rec (D : Integer := 7) is record
      C : Integer := 0;
   end record;
   type Outer (N : Integer) is record
      Fixed : Rec (N);
      Free  : Rec;
   end record;
   type List is array (1 .. 2) of Rec (3);

   X : Rec (3);
   Y : Rec;
   O : Outer (3);
   L : List;

   generic
      P : in out Rec;
   procedure Set (Name : String);

   procedure Set (Name : String) is
   begin
      P := (3, 1);
      P := (7, 2);
      Put_Line (Name & P.D'Image & P.C'Image);
   exception
      when Constraint_Error =>
         Put_Line (Name & P.D'Image & P.C'Image & " constrained");
   end Set;

   procedure Set_X is new Set (X);
   procedure Set_Y is new Set (Y);
   procedure Set_Fixed is new Set (O.Fixed);
   procedure Set_Free is new Set (O.Free);
   procedure Set_Element is new Set (L (2));

   R1 : Rec renames X;
   R2 : Rec renames R1;
begin
   Set_X ("X");
   Set_Y ("Y");
   Set_Fixed ("Fixed");
   Set_Free ("Free");
   Set_Element ("Element");
   R2 := (3, 5);
   Put_Line (X.C'Image);
   R2 := (8, 5);
   Put_Line ("wrong");
exception
   when Constraint_Error => Put_Line ("R2 is constrained");
end Renamed_Constrained;
