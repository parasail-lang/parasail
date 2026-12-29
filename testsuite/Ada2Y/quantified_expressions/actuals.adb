--  Quantified and other expressions as the only argument of a pragma, a call
--  or an instance, where they need no parentheses of their own
with Ada.Text_IO; use Ada.Text_IO;
procedure Actuals is
   T : constant array (1 .. 3) of Integer := [1, 2, 30];
   I : constant Integer := 100;

   generic
      B : Boolean;
      I : Integer := 7;
   procedure Show;
   procedure Show is
   begin
      Put_Line (B'Image & I'Image);
   end Show;

   procedure P1 is new Show ((for some I in T'Range => T (I) > 20));
   procedure P2 is new Show (for all I in T'Range => T (I) > 20);
   procedure P3 is new Show (B => (for some E of T => E > 20), I => I);
   procedure P4 is new Show
     (B => (declare N : constant Integer := 3; begin T (N) = 30));
   procedure P5 is new Show
     (for all K in 1 .. 2 => (for some I in 2 .. 3 => T (I) > T (K)));

   function Id (B : Boolean) return Boolean is (B);

   pragma Assertion_Policy (Check);
   pragma Assert (for all E of T => E > 0);
begin
   P1;
   P2;
   P3;
   P4;
   P5;
   Put_Line (Id (for some E of T => E = 2)'Image);
   pragma Assert (if I > 10 then (for some E of T => E = 1));
   begin
      pragma Assert (for some E of T => E = 3);
      Put_Line ("no exception");
   exception
      when others =>
         Put_Line ("assertion failed");
   end;
end Actuals;
