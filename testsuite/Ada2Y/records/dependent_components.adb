with Ada.Text_IO; use Ada.Text_IO;
--  Components whose bounds or discriminants depend on a discriminant, in
--  aggregates: the value of an array gets the bounds of the component
procedure Dependent_Components is
   type Ints is array (Integer range <>) of Integer;
   type Inner (D : Integer) is record
      F : Integer;
   end record;
   subtype Small is Integer range 0 .. 20;
   type Rec (D : Small := 1; E : Small := 3) is record
      A : Ints (1 .. D);
      S : String (3 .. E);
      I : Inner (D);
   end record;
   type Pair is record
      X, Y : Integer := 5;
   end record;

   procedure Show (R : Rec) is
   begin
      Put_Line (R.A'First'Image & R.A'Last'Image & R.S'First'Image
        & R.S'Last'Image & " " & R.S & R.A (R.D)'Image & R.I.F'Image);
   end Show;

   function Make (D : Integer) return Rec is
     (D, D + 2, (1 .. D => 7), (1 .. D => 'x'), (D, 8));

   Text : constant String := "abcdef";
   R : Rec := (2, 4, (1, 2), Text (5 .. 6), (2, 3));
   P : Pair := (1, others => <>);
begin
   Show (R);
   R := (D => 3, E => 5, A => (4, 5, 6), S => Text (1 .. 3), I => (3, 9));
   Show (R);
   Show (Make (4));
   Put_Line (P.X'Image & P.Y'Image);
   begin
      R := (D => 2, E => 4, A => (1, 2), S => Text, I => (2, 1));
      Put_Line ("wrong");
   exception
      when Constraint_Error => Put_Line ("wrong length");
   end;
   begin
      R := (D => 2, E => 4, A => (1, 2), S => "ab", I => (3, 1));
      Put_Line ("wrong");
   exception
      when Constraint_Error => Put_Line ("wrong discriminant");
   end;
   Show (R);
end Dependent_Components;
