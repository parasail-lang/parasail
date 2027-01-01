--  Limited controlled objects with a discriminant constraint are not copied
with Ada.Text_IO; use Ada.Text_IO; with Ada.Finalization;
procedure Constrained_Parts is
   type C is new Ada.Finalization.Controlled with record N : Integer := 0; end record;
   overriding procedure Adjust (X : in out C);
   overriding procedure Finalize (X : in out C);
   overriding procedure Adjust (X : in out C) is
   begin X.N := X.N + 1;  Put_Line ("adjC" & X.N'Image); end;
   overriding procedure Finalize (X : in out C) is
   begin Put_Line ("finC" & X.N'Image); end;
   type D (Bad : Boolean := False) is new Ada.Finalization.Limited_Controlled with record N : Integer := 0; I : C; end record;
   overriding procedure Finalize (X : in out D);
   overriding procedure Finalize (X : in out D) is
   begin Put_Line ("finD" & X.N'Image); end;
   subtype DT is D (True); function I0 return C is (Ada.Finalization.Controlled with N => 100);
   function F (N : Integer) return D is ((Ada.Finalization.Limited_Controlled with True, N => N, I => I0));
   function G (N : Integer) return DT is ((Ada.Finalization.Limited_Controlled with True, N => N, I => I0));
   function H (N : Integer) return DT is (F (N));
   type Rec is limited record A : DT; end record;
   type Arr is array (1 .. 2) of DT;
   procedure P (X : DT) is begin Put_Line ("P" & X.N'Image); end;
   procedure Q (X : in out DT) is begin X.N := X.N + 1; end;
begin
   Put_Line ("1"); declare X : DT := F (1); begin null; end;
   Put_Line ("2"); declare X : DT := G (2); begin P (X); Q (X); end;
   Put_Line ("3"); declare X : D := H (3); begin P (X); Q (X); end;
   Put_Line ("4"); declare X : Rec := (A => F (4)); begin P (X.A); Q (X.A); end;
   Put_Line ("5"); declare X : Arr := (F (5), G (6)); begin P (X (1)); Q (X (2)); end;
   Put_Line ("6"); P (F (7));
   Put_Line ("7"); declare X : DT := (F (8)); begin null; end;
   Put_Line ("8"); declare type A is access DT; X : A := new DT'(F (9)); begin P (X.all); end;
   Put_Line ("9"); declare X : D renames F (10); begin null; end;
   Put_Line ("10"); declare X : Rec := (A => <>); begin null; end;
   begin declare X : Rec := (A => (Ada.Finalization.Limited_Controlled with False, N => 11, I => I0)); begin null; end;
   exception when Constraint_Error => Put_Line ("CE"); end;
   Put_Line ("end");
end Constrained_Parts;
