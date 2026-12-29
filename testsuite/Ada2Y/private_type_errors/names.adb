--  Uses of private types outside their package: names of the private part.
--  GNAT rejects the same lines; the others are correct.
with Pk; use type Pk.I;
procedure Names is
   Vi, Wi : Pk.I := Pk.Mk;
   Vf : Pk.F := Pk.Mk;
   Ve : Pk.E := Pk.Mk;
   Vm : Pk.M := Pk.Mk;
   Va : Pk.A := Pk.Mk;
   Vr : Pk.R := Pk.Mk;
   Vp : Pk.Ptr := Pk.Mk;
   Vl, Wl : Pk.L;
   Vd : Pk.D (1);
   Vs : Pk.S := Pk.Mk;
   Vt : Pk.Tag;
   Vdt : Pk.Dtag;
   N : Integer := 1;
   B : Boolean;
   function Id (X : Integer) return Integer is (X);
   use Pk;
begin
   N := Pk.Hidden;
   N := Hidden;
   N := Pk.Secret;
   N := Secret;
   Ve := Red;
   declare X : Pk.Helper; begin null; end;
   declare X : Helper; begin null; end;
   N := Id (Pk.Hidden) + Vt.T1;
   for X of Va loop null; end loop;
end Names;
