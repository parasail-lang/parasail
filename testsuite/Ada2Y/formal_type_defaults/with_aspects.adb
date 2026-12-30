--  Defaults of formal types, before and without aspects (RM 12.5 (2.1/5))
with Ada.Text_IO; use Ada.Text_IO;
procedure With_Aspects is

   package Shapes is
      type Shape is tagged record
         Sides : Integer := 4;
      end record;
      type Triangle is new Shape with null record;
      type Drawable is interface;
      type Buffer (Length : Natural) is record
         Text : String (1 .. Length);
      end record;
   end Shapes;
   use Shapes;

   type Color is (Red, Green, Blue);

   generic
      type A is private or use Integer with Nonblocking;
      type B is private with Nonblocking;
      type C is new Integer or use Positive with Nonblocking;
      type D is new Integer with Nonblocking;
      type E is new Integer or use Natural;
      type F is new Shape with private or use Triangle with Nonblocking;
      type G is new Shape with private with Nonblocking;
      type H is new Shape with private;
      type I is (<>) or use Color;
      type J is tagged or use Shape;
      type K is interface and Drawable or use Drawable;
      type L (Length : Natural) is private or use Buffer;
      type M is tagged limited private or use Shape;
      type N (<>) is private or use String;
   package Many is
      procedure Print;
      First : I := I'First;
      First_C : C := C'First;
      First_E : E := E'First;
   end Many;

   package body Many is
      procedure Print is
      begin
         Put_Line (First'Image & First_C'Image & First_E'Image);
      end Print;
   end Many;

   --  D, G and H have no default
   package P is new Many
     (B => Character, D => Integer, G => Shape, H => Triangle);
   package Q is new Many
     (Float, Float, Integer, Integer, Integer, Shape, Shape, Shape, Boolean);

   --  A default is not used if there is an actual type of the same name
   generic
      type Color is (<>) or use With_Aspects.Color;
   procedure Show_Colors;
   procedure Show_Colors is
   begin
      for X in Color loop
         Put (X'Image & " ");
      end loop;
      New_Line;
   end Show_Colors;

   procedure Show is new Show_Colors;
   procedure Show_Booleans is new Show_Colors (Boolean);
begin
   P.Print;
   Q.First_C := -1;
   Q.Print;
   Show;
   Show_Booleans;
end With_Aspects;
