--  Discriminants and variant parts

with Ada.Text_IO; use Ada.Text_IO;
procedure Variants is
   type Kind is (Circle, Square, Tri, Nothing);
   type Rec (N : Natural) is record
      A : Integer := N * 2;
      S : String (1 .. N) := (others => 'x');
      B : Boolean := True;
   end record;
   type Shape (K : Kind := Circle) is record
      Id : Integer := 7;
      case K is
         when Circle => Radius : Integer := 5;
         when Square | Tri =>
            Side : Integer := 6;
            Name : String (1 .. 3) := "abc";
         when others => null;
      end case;
   end record;
   subtype Rec3 is Rec (3);
   subtype Sq is Shape (Square);
   R : Rec (4);
   R3 : Rec3;
   S : Shape;
   Q : Sq;
   T : Shape (Tri);
   P : access Rec := new Rec (2);
   type Outer (M : Natural) is record
      In1 : Rec (M);
      T2 : Shape;
   end record;
   O : Outer (5);
   procedure Show (X : Rec) is
   begin
      Put_Line (X.N'Image & X.A'Image & " " & X.S & Integer'Image (X.S'Length) & Boolean'Image (X.B));
   end Show;
   procedure Need3 (X : Rec3) is
   begin
      Put_Line ("ok3" & X.N'Image);
   end Need3;
begin
   Show (R); Show (R3); Show (P.all); Show (O.In1);
   Put_Line (S.K'Image & S.Id'Image & S.Radius'Image);
   Put_Line (Q.K'Image & Q.Side'Image & Q.Name);
   S := Q;
   Put_Line (S.K'Image & S.Side'Image);
   S := (Circle, 1, 2);
   Put_Line (S.K'Image & S.Id'Image & S.Radius'Image);
   S := (K => Nothing, Id => 3);
   Put_Line (S.K'Image & S.Id'Image);
   R3 := (3, 1, "xyz", False);
   Show (R3);
   R3 := (N => 3, A => 9, S => "uvw", B => True);
   Show (R3);
   Put_Line (Boolean'Image (R in Rec3) & Boolean'Image (R3 in Rec3));
   Put_Line (Boolean'Image (R3 = (3, 9, "uvw", True)));
   begin
      R := R3;
      Put_Line ("no check 1");
   exception when Constraint_Error => Put_Line ("ce1");
   end;
   begin
      Q := S;
      Put_Line ("no check 2");
   exception when Constraint_Error => Put_Line ("ce2");
   end;
   begin
      Need3 (R);
      Put_Line ("no check 3");
   exception when Constraint_Error => Put_Line ("ce3");
   end;
   Need3 (R3);
end Variants;
