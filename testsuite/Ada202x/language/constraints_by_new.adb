--  Array and discriminant constraints of access and derived types

with Ada.Text_IO; use Ada.Text_IO;
procedure Constraints_By_New is
   type C is range 1 .. 100;
   type P is array (Natural range <>, Boolean range <>) of C;
   type T is new P (5 .. 7, False .. True);
   type E is (Red, Green, Blue);
   type A1 is array (E range <>) of Integer;
   type Ac is access A1;
   subtype Ac2 is Ac (Red .. Green);
   type Rec (D : Integer) is record X : Integer; end record;
   type Rc is access Rec;
   R1 : Rc (3) := new Rec'(3, 4);
   N : Natural := 1;
   type D3 is new Rec (3);
   Z : D3 := (3, 5);
   Q : Ac2 := new A1'(1, 2);
   Lt : E;
begin
   Put_Line (Integer'Image (T'First (1)) & T'Last (2)'Image);
   Put_Line (Z.X'Image & Z.D'Image);
   Q := new A1'(Red => 1, Green => 5);
   Put_Line (Q (Green)'Image);
   begin
      Q := new A1'(Red => 1);
      Put_Line ("no exc");
   exception when Constraint_Error => Put_Line ("CE");
   end;
   begin
      R1 := new Rec'(4, 4);
      Put_Line ("no exc");
   exception when Constraint_Error => Put_Line ("CE");
   end;
   declare
      subtype S is E range E'Val (N) .. E'Val (2);
   begin
      Put_Line (S'First'Image);
   end;
end Constraints_By_New;
