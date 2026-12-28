with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
procedure Postconditions is
   --  Postconditions that refer to a component of the result, or only to
   --  what a parameter designates
   type Ref is access all Integer;
   package P is
      type Pair is record
         A, B : Integer;
      end record;
      function Make (K : Integer) return Pair with Post => Make'Result.B = 2;
      procedure Set (X : Ref; N : Integer) with Post => X.all = 2;
   end P;
   package body P is
      function Make (K : Integer) return Pair is ((1, K));
      procedure Set (X : Ref; N : Integer) is
      begin
         X.all := N;
      end Set;
   end P;
   A : Ref := new Integer'(7);
begin
   Put_Line (P.Make (2).B'Image);
   begin
      Put_Line (P.Make (3).B'Image);
   exception
      when Assertion_Error => Put_Line ("wrong component");
   end;
   P.Set (A, 2);
   Put_Line (A.all'Image);
   begin
      P.Set (A, 3);
      Put_Line ("not reached");
   exception
      when Assertion_Error => Put_Line ("wrong object" & A.all'Image);
   end;
end Postconditions;
