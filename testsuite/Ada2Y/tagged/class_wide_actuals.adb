--  Generic units whose actual type is class-wide, for an abstract type
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Indefinite_Doubly_Linked_Lists;
procedure Class_Wide_Actuals is
   package P is
      type Shape is abstract tagged null record;
      function Area (S : Shape) return Integer is abstract;
      type Sq is new Shape with record N : Integer; end record;
      function Area (S : Sq) return Integer is (S.N * S.N);
   end P;
   use P;
   subtype Any_Shape is Shape'Class;
   generic
      type T (<>) is private;
   package Box is
      type Ref is access T;
      function Get (R : Ref) return T;
      function Copy (R : Ref) return Ref;
   end Box;
   package body Box is
      function Get (R : Ref) return T is (R.all);
      function Copy (R : Ref) return Ref is
         X : constant T := R.all;
      begin
         return new T'(X);
      end Copy;
   end Box;
   package B1 is new Box (Shape'Class);
   package B2 is new Box (Any_Shape);
   package Vectors is new Ada.Containers.Indefinite_Vectors (Positive, Shape'Class);
   package Lists is new Ada.Containers.Indefinite_Doubly_Linked_Lists (Any_Shape);
   S2 : constant Sq := (N => 2);
   S3 : constant Sq := (N => 3);
   R1 : B1.Ref := new Shape'Class'(Shape'Class (S2));
   R2 : B2.Ref := new Any_Shape'(Any_Shape (S3));
   VV : Vectors.Vector; LL : Lists.List;
begin
   Put_Line (B1.Get (B1.Copy (R1)).Area'Image);
   Put_Line (B2.Get (B2.Copy (R2)).Area'Image);
   VV.Append (Sq'(N => 4)); LL.Append (Sq'(N => 5));
   Put_Line (Integer'Image (VV.Element (1).Area) & Integer'Image (LL.First_Element.Area));
end Class_Wide_Actuals;
