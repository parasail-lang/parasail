--  Uses of private types outside their package: components and aggregates.
--  GNAT rejects the same lines; the others are correct.
with Pk; use type Pk.I;
procedure Components is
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
   N := Vt.T1;
   N := Vdt.T2;
   N := Vdt.T1;
   declare type Ext is new Pk.Tag with null record; X : Ext; begin N := X.T1; end;
   declare type Ext is new Pk.Tag with record Z : Integer; end record; X : Ext := (T1 => 1, Z => 2); begin null; end;
   declare type Ext is new Pk.Tag with record Z : Integer; end record; X : Ext := (Pk.Tag with Z => 2); begin N := X.Z; end;
   Vt := (T1 => 1);
   Pk.L (Vl) := Wl;
   N := Id (Vr.X);
   Vf := Vf * 2.0;
   B := Vm /= 3;
   if Vi > Wi then null; end if;
   while Vi <= Wi loop null; end loop;
   Vi := Pk.I'Value ("1");
end Components;
