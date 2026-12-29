with Ada.Text_IO; use Ada.Text_IO;
--  What the name of a missing component is used for
procedure Uses is
   type Inner is record A, B : Integer := 0; end record;
   type Arr is array (1 .. 3) of Integer;
   type R (D : Integer := 1) is record
      Common : Integer := 0;
      case D is
         when 1 => X : Integer := 1; I : Inner; V : Arr := (others => 0);
            S : String (1 .. 3) := "abc";
         when 2 | 3 => Y : Float := 2.0;
            case D is when 2 => Z : Integer := 5; when others => null;
               end case;
         when others => null;
      end case;
   end record;
   type P is access R;
   O : R (2); Q : P := new R (2); N : Integer := 0; C : constant R := (D => 4,
      Common => 1);
   procedure Set (X : out Integer) is begin X := 7; end Set;
   procedure Upd (X : in out Integer) is begin X := X + 1; end Upd;
   procedure Look (X : Integer) is begin N := X; end Look;
   procedure Upd_R (X : in out Inner) is begin X.A := 3; end Upd_R;
   function Make (D : Integer) return R is (case D is when 1 => R'(D => 1,
      others => <>), when 2 => R'(D => 2, others => <>), when others => (D =>
      4, Common => 0));
   type Der is new R; W : Der (2);
   procedure Try (K : Integer) is
   begin
      case K is
         when 1 => N := O.X;
         when 2 => O.X := 5;
         when 3 => O.I.A := 5;
         when 4 => O.I := (1, 2);
         when 5 => O.V (2) := 5;
         when 6 => O.V := (1, 2, 3);
         when 7 => O.V (1 .. 2) := (1, 2);
         when 8 => Set (O.X);
         when 9 => Upd (O.X);
         when 10 => Look (O.X);
         when 11 => Upd_R (O.I);
         when 12 => Q.X := 5;
         when 13 => N := Q.X;
         when 14 => declare Z : Integer renames O.X; begin N := Z; end;
         when 15 => declare Z : Integer renames O.X; begin null; end;
         when 16 => N := O.I.A;
         when 17 => N := O.V (2);
         when 18 => null;
         when 19 => N := Make (2).X;
         when 20 => O.S (1) := 'x';
         when 21 => W.X := 3;
         when 22 => for E of O.V loop E := 1; end loop;
         when 23 => N := O.V'Length;
         when 24 => O.S := "xyz";
         when 25 => O.X := O.X;
         when 26 => for I in O.V'Range loop O.V (I) := 1; end loop;
         when 27 => if O.X = 3 then null; end if;
         when 28 => null;
         when 29 => N := R (W).X;
         when 30 => Q.all.V (1) := 3;
         when others => O.Y := 1.0; O.Z := 3; Q.Z := 4;
            Put_Line (Integer'Image (O.Z + Q.Z));
      end case;
      Put_Line (K'Image & " no exception");
   exception when Constraint_Error => Put_Line (K'Image & " CE");
      when others => Put_Line (K'Image & " other");
   end Try;
begin
   for K in 1 .. 31 loop Try (K); end loop;
end Uses;
