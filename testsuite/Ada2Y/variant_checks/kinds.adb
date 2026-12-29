with Ada.Text_IO; use Ada.Text_IO;
with Kinds_Types; use Kinds_Types;
--  Kinds of types and variants: a component that the object lacks raises
--  Constraint_Error, and others do not
procedure Kinds is
   Calls : Natural := 0; N : Integer := 0; S : String (1 .. 3);
   Sh : Shape (Circle) := (Circle, 1, 2);
   function Next return access Shape is begin Calls := Calls + 1;
      return new Shape'(Square, 5, 7); end Next;
   function Val return Shape is begin Calls := Calls + 1; return (Square, 5,
      7); end Val;
   type Arr is array (1 .. 3) of Shape; A : Arr := (others => (Square, 1, 1));
   type Outer is record S : Shape; T : Shape (Circle); end record;
      O : Outer := (S => (Square, 0, 0), T => (Circle, 0, 0));
   package Ints is new Gen (Integer, 3); package Flts is new Gen (Float, 4);
   G : Ints.Rec (True); H : Flts.Rec (False); L : Lim (2); D : Deriv (1);
      D3 : Deriv (3); C : Ch ('x'); T : Tag (True); T2 : Tag_Ext (False);
   Big : Mult (2, True); Neg : Rng (-3);
   procedure CW (X : in out Tag'Class) is begin X.On := 3; N := X.On; end CW;
   procedure Bump (X : in out Integer) is begin X := X + 1; end Bump;
   procedure Try (K : Integer) is begin
      Calls := 0; N := 0;
      case K is
         when 1 => Sh.Radius := 3; N := Sh.Radius;
         when 2 => Sh.Side := 3;
         when 3 => Next.Side := 4;
         when 4 => Next.Radius := 4;
         when 5 => N := Val.Side;
         when 6 => N := Val.Radius;
         when 7 => A (2).Side := 4; N := A (2).Side;
         when 8 => A (2).Radius := 4;
         when 9 => O.S.Side := 4; O.T.Radius := 9; N := O.S.Side + O.T.Radius;
         when 10 => O.T.Side := 4;
         when 11 => O.S := (Circle, 1, 2); O.S.Radius := 5; N := O.S.Radius;
            O.S.Side := 1;
         when 12 => G.V := 5; N := G.V;
         when 13 => H.V := 5.0;
         when 14 => H.W := 5; N := H.W;
         when 15 => G.W := 5;
         when 16 => L.B := 5; N := L.B;
         when 17 => L.A := 5;
         when 18 => D.A := 5; N := D.A;
         when 19 => D.B := 5;
         when 20 => D3.Rest := 5; N := D3.Rest;
         when 21 => D3.A := 5;
         when 22 => C.Letter := 5; N := C.Letter;
         when 23 => C.Digit := 5;
         when 24 => CW (T); N := T.On;
         when 25 => CW (T2);
         when 26 => T2.On := 1;
         when 27 => Big.I2 := 4; N := Big.I2;
         when 28 => Big.I1 := 4;
         when 29 => Big.F := 4;
         when 30 => Neg.Minus := 4; N := Neg.Minus;
         when 31 => Neg.Zero := 4;
         when 32 => Bump (Sh.Radius); N := Sh.Radius;
         when 33 => Bump (A (1).Side); N := A (1).Side;
         when 34 => declare X : Integer renames Sh.Radius; begin X := X + 1;
            N := Sh.Radius; end;
         when 36 => declare P : access Integer := G.Al'Access; begin
            P.all := 8; N := G.Al; end;
         when 37 => declare P : access Integer := H.Al2'Access; begin
            P.all := 8; N := H.Al2; end;
         when 38 => declare P : access Integer := G.Al2'Access; begin
            P.all := 8; end;
         when 39 => Text_Of (Sh, S); Put (S);
         when 40 => Area (Sh); N := Sh.Radius;
         when 41 => N := (if Sh.Kind = Circle and then Sh.Radius > 0 then
            1 else 0);
         when 42 => if (for some X in 1 .. 3 => A (X).Radius = 1) then N := 1;
            end if;
         when 43 => if (for all X in A'Range => A (X).Side >= 1) then N := 1;
            end if;
         when 44 => N := Shape'(Square, 1, 2).Side;
         when 45 => N := Shape'(Square, 1, 2).Radius;
         when 46 => for X of A loop X.Side := X.Side + 1; N := N + X.Side;
            end loop;
         when 47 => for X of A loop X.Radius := X.Radius + 1; end loop;
         when 48 => Priv.Check (N);
         when others => Priv.Check_Bad (N);
      end case;
      Put_Line (K'Image & N'Image & Calls'Image & " ok");
   exception when Constraint_Error =>
      Put_Line (K'Image & Calls'Image & " CE"); when others =>
      Put_Line (K'Image & " other");
   end Try;
begin
   for K in 1 .. 49 loop
      if K /= 35 then
         Try (K);
      end if;
   end loop;
end Kinds;
