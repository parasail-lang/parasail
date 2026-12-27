with Ada.Text_IO; use Ada.Text_IO;
procedure Policy is
   function T (S : String; R : Boolean) return Boolean is begin Put_Line ("eval " & S); return R; end T;
   package Off is
      pragma Assertion_Policy (Ignore);
      subtype E is Integer with Dynamic_Predicate => E mod 2 = 0;
      procedure P (X : Integer) with Pre => T ("pre", X > 0), Post => T ("post", X > 0);
      subtype F is Integer with Static_Predicate => F in 1 | 3;
   end Off;
   package body Off is
      procedure P (X : Integer) is begin Put_Line ("P"); end P;
   end Off;
   package On is
      subtype E2 is Off.E with Dynamic_Predicate => E2 > 0;
      subtype E3 is Off.E;
      procedure P (X : Integer) with Pre => T ("pre", X > 0), Post => T ("post", X < 0);
   end On;
   package body On is
      procedure P (X : Integer) is begin Put_Line ("P"); end P;
   end On;
   A : Off.E := 1; Two : Integer := 2; B : Off.F := 3; C : On.E2 := 2; D : On.E3 := 4;
begin
   Put_Line (Boolean'Image (A in Off.E) & Boolean'Image (A'Valid) & Boolean'Image (B'Valid));
   Off.P (0);
   begin On.P (1); exception when others => Put_Line ("raised"); end;
   begin C := 3; Put_Line ("bad"); exception when others => Put_Line ("raised"); end;
   for I in Off.F loop Put (I'Image); end loop; New_Line;
   declare pragma Assertion_Policy (Assert => Ignore); begin pragma Assert (T ("off", False)); null; end;
   begin pragma Assert (T ("on", False)); Put_Line ("bad"); exception when others => Put_Line ("raised"); end;
   declare
      pragma Assertion_Policy (Dynamic_Predicate => Ignore);
      subtype G is Integer with Dynamic_Predicate => G > 0;
      X : G := A - 2;
   begin
      Put_Line (X'Image & Boolean'Image (X in G));
   end;
end Policy;
