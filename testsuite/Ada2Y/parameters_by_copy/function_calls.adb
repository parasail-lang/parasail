--  The check when a function within an expression copies a parameter back
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Assertions;
procedure Function_Calls is
   pragma Assertion_Policy (Check);
   subtype Small is Integer range 1 .. 5;
   subtype Even is Integer with Dynamic_Predicate => Even mod 2 = 0;
   type Arr is array (1 .. 3) of Small;
   type Rec is record C : Small := 1; end record;
   type New_Int is new Integer range -100 .. 100;
   type Small_Ptr is access Small;
   type Color is (Red, Green, Blue);
   subtype Warm is Color range Red .. Green;

   N : Integer := 0;

   function Set (X : in out Integer; To : Integer) return Integer is
   begin
      X := To; N := N + 1;
      return To;
   end Set;
   function Put_Out (X : out Integer; To : Integer) return Boolean is
   begin
      X := To;
      return True;
   end Put_Out;
   function Next (C : in out Color) return Boolean is
   begin
      C := Color'Succ (C); return True;
   end Next;
   generic
      type T is range <>;
   function Bump (X : in out T) return T;
   function Bump (X : in out T) return T is
   begin
      X := X + 1; return X;
   end Bump;
   function Two (A, B : in out Integer) return Integer is
   begin
      A := 3; B := 9; return 0;
   end Two;
   function Bump_Int is new Bump (Integer);

   procedure Report (Name : String; X : Integer; Raised : Boolean) is
   begin
      Put_Line (Name & X'Image & (if Raised then " raised" else " ok"));
   end Report;

   V : Small := 2;
   E : Even := 2;
   A : Arr := (1, 2, 3);
   R : Rec;
   Q : Small_Ptr := new Small'(4);
   W : Warm := Red;
   M : New_Int := 5;
   I : Integer := 1;

   function Index return Integer is
   begin
      I := I + 1; return I;
   end Index;
begin
   begin I := 1; if Set (V, 4) > 0 then Report ("ok", V, False); end if;
   exception when Constraint_Error => Report ("ok", V, True); end;
   begin if Set (V, 7) > 0 then Report ("v", V, False); end if;
   exception when Constraint_Error => Report ("v", V, True); end;
   begin if Put_Out (V, 9) then Report ("out", V, False); end if;
   exception when Constraint_Error => Report ("out", V, True); end;
   declare Z : Integer; begin
      Z := 1 + Set (A (2), 8); Report ("a" & Z'Image, A (2), False);
   exception when Constraint_Error => Report ("a", A (2), True); end;
   declare Z : Integer; begin
      Z := Set (A (Index), 5) + 0; Report ("idx" & Z'Image, A (2), False);
   exception when Constraint_Error => Report ("idx", A (2), True); end;
   Put_Line ("I" & I'Image);
   declare Z : Integer := Set (R.C, 6); begin Report ("r" & Z'Image, R.C, False); end;
exception when Constraint_Error => Report ("r", R.C, True);
   begin if Set (Q.all, 6) = 6 then Report ("q", Q.all, False); end if;
   exception when Constraint_Error => Report ("q", Q.all, True); end;
   begin if Set (E, 6) = 6 then Report ("e", E, False); end if;
   exception when Ada.Assertions.Assertion_Error => Report ("e", E, True); end;
   begin if Set (E, 7) = 7 then Report ("e", E, False); end if;
   exception when Ada.Assertions.Assertion_Error => Report ("e", E, True); end;
   begin if Next (W) then Put_Line (W'Image); end if;
      if Next (W) then Put_Line (W'Image); end if;
   exception when Constraint_Error => Put_Line (W'Image & " raised"); end;
   begin V := 5; if Bump_Int (V) = 6 then Report ("g", V, False); end if;
   exception when Constraint_Error => Report ("g", V, True); end;
   begin if Set (Integer (M), 77) = 77 then Report ("c", Integer (M), False); end if;
   exception when Constraint_Error => Report ("c", Integer (M), True); end;
   begin if Set (Integer (M), 177) = 177 then Report ("c", Integer (M), False); end if;
   exception when Constraint_Error => Report ("c", Integer (M), True); end;
   begin if Two (A (1), A (3)) = 0 then Report ("two", A (1), False); end if;
   exception when Constraint_Error => Report ("two", A (3), True); end;
   begin if (if Set (V, 3) = 3 then Set (V, 11) > 0 else False) then Report ("cond", V, False); end if;
   exception when Constraint_Error => Report ("cond", V, True); end;
   begin while Bump_Int (V) < 99 loop null; end loop;
   exception when Constraint_Error => Report ("while", V, True); end;
   declare
      function Nested (X : in out Small) return Integer is (Bump_Int (X));
      F : access function (X : in out Integer; To : Integer) return Integer := Set'Access;
   begin
      V := 4; I := Nested (V); Report ("nest", V, False);
      begin I := Nested (V); Report ("nest", V, False);
      exception when Constraint_Error => Report ("nest", V, True); end;
      I := F (V, 8); Report ("f", V, False);
   exception when Constraint_Error => Report ("f", V, True); end;
   Put_Line ("N" & N'Image);
end Function_Calls;
