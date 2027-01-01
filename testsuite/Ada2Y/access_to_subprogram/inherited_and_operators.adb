--  The attribute Access of inherited operations of tagged types, of operators,
--  and of subprograms of local packages and instances
with Ada.Text_IO; use Ada.Text_IO;
procedure Inherited_And_Operators is
   package Shapes is
      type Shape is tagged record
         Size : Integer := 1;
      end record;
      procedure Show (S : Shape);
      procedure Grow (S : in out Shape; By : Integer);
      function Area (S : Shape) return Integer is (S.Size * S.Size);
   end Shapes;
   package body Shapes is
      procedure Show (S : Shape) is
      begin
         Put_Line ("size" & S.Size'Image);
      end Show;
      procedure Grow (S : in out Shape; By : Integer) is
      begin
         S.Size := S.Size + By;
      end Grow;
   end Shapes;

   package Squares is
      type Square is new Shapes.Shape with null record;
      overriding procedure Show (S : Square);
   end Squares;
   package body Squares is
      procedure Show (S : Square) is
      begin
         Put_Line ("square" & S.Size'Image);
      end Show;
   end Squares;

   type Local is new Shapes.Shape with null record;

   type Show_Ptr is access procedure (S : Squares.Square);
   type Grow_Ptr is access procedure (S : in out Squares.Square; By : Integer);
   type Area_Ptr is access function (S : Local) return Integer;
   Sh : constant Show_Ptr := Squares.Show'Access;
   Gr : constant Grow_Ptr := Squares.Grow'Access;
   Ar : constant Area_Ptr := Area'Access;
   Sq : Squares.Square;
   Lo : Local := (Size => 7);

   type Binary is access function (X, Y : Integer) return Integer;
   function "-" (X, Y : Integer) return Integer is (Integer'Max (X, Y));
   Max : constant Binary := "-"'Access;

   procedure Put (X : Integer) is
   begin
      Put_Line (X'Image);
   end Put;
   procedure Renamed (X : Integer) renames Put;
   type Put_Ptr is access procedure (X : Integer);
   Pu : constant Put_Ptr := Renamed'Access;

   type Table is array (Boolean) of Binary;
   function Sum (X, Y : Integer) return Integer is (X + Y);
   T : constant Table := (False => Sum'Access, True => "-"'Access);

   generic
      Step : Integer;
   package Counter is
      type Ptr is access function (X : Integer) return Integer;
      function Next (X : Integer) return Integer is (X + Step);
      function Get return Ptr is (Next'Access);
   end Counter;

   procedure Nested is
      package By_Two is new Counter (2);
      package By_Ten is new Counter (10);
      P : constant By_Two.Ptr := By_Two.Get;
      Q : By_Ten.Ptr := By_Ten.Get;
   begin
      Put (P (1));
      Put (Q (1));
      Q := By_Two.Next'Access;
      Put (Q (1));
   end Nested;

   type Event is access protected procedure;
   Last : Event;
   protected type Button (Number : Integer) is
      procedure Press;
      procedure Register;
   end Button;
   protected body Button is
      procedure Press is
      begin
         Put_Line ("pressed" & Number'Image);
      end Press;
      procedure Register is
      begin
         Last := Press'Access;
      end Register;
   end Button;
   One : Button (1);
   Two : Button (2);
begin
   Gr (Sq, 4);
   Sh (Sq);
   Put (Ar (Lo));
   Put (Max (3, 9));
   Pu (5);
   for B in Boolean loop
      Put (T (B) (3, 9));
   end loop;
   Nested;
   One.Register;
   Last.all;
   Two.Register;
   Last.all;
end Inherited_And_Operators;
