--  Class-wide images of types that are not declared in a package

with Ada.Text_IO; use Ada.Text_IO;
procedure Local_Classes is
   type R is tagged record A : Integer := 1; end record;
   type E is new R with record B : Integer := 2; end record;
   package P is
      type Q is tagged record A : Integer := 1; end record;
   end P;
   procedure Show (X : R'Class) is begin Put_Line (X'Image); end Show;
   procedure Show (X : P.Q'Class) is begin Put_Line (X'Image); end Show;
   XE : E; XR : R;
begin
   Show (XR); Show (XE);
   declare
      type L is new P.Q with record C : Integer := 3; end record;
      type M is new R with record D : Integer := 4; end record;
      XL : L; XM : M;
   begin
      Show (XL); Show (XM);
   end;
end Local_Classes;
