--  Generic units for an access-to-class type: "=" for this type does not apply
--  to values of an anonymous type that designates another type
with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;
procedure Access_To_Class_Elements is

   package Shapes is
      type Shape is interface;
      function Area (S : Shape) return Natural is abstract;
      type Square is new Shape with record Side : Natural; end record;
      function Area (S : Square) return Natural is (S.Side ** 2);
      type Shape_Access is access all Shape'Class;
   end Shapes;
   use Shapes;

   generic
      type Element_Type is private;
      with function "=" (Left, Right : Element_Type) return Boolean is <>;
   package Holders is
      type View (Element : not null access Element_Type) is null record;
      function Same_Object (Left, Right : View) return Boolean is
        (Left.Element = Right.Element);
      function Same_Value (Left, Right : View) return Boolean is
        (Left.Element.all = Right.Element.all);
   end Holders;

   package Shape_Holders is new Holders (Shape_Access);
   package Shape_Lists is
     new Ada.Containers.Vectors (Positive, Shape_Access);

   A : aliased Square := (Side => 2);
   B : aliased Square := (Side => 3);
   P, Q : aliased Shape_Access := A'Access;
   use Shape_Holders;
   First  : constant View := (Element => P'Access);
   Second : constant View := (Element => Q'Access);
   List   : Shape_Lists.Vector;
begin
   Put_Line (Same_Object (First, First)'Image
             & ' ' & Same_Object (First, Second)'Image
             & ' ' & Same_Value (First, Second)'Image);
   List.Append (A'Access);
   List.Append (B'Access);
   for Item of List loop
      Put (Item.Area'Image);
   end loop;
   New_Line;
   Put_Line (List.Find_Index (B'Access)'Image);
end Access_To_Class_Elements;
