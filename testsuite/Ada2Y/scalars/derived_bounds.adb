--  Bounds and images of types derived from constrained integer subtypes
with Ada.Text_IO; use Ada.Text_IO;
procedure Derived_Bounds is
   subtype Small is Integer range 3 .. 9;
   type Count is new Natural;
   type Order is new Positive range 1 .. 20;
   type Level is new Small;
   type Row is array (Level) of Integer;
   type Line is array (Order range <>) of Integer;

   function Next (N : Level) return Level is (N + 1);
   function Next (N : Order) return Order is (N + 2);

   Values : constant Row := [for L in Level => 10 * Integer (L)];
   Part   : constant Line (4 .. 6) := [1, 2, 3];
begin
   Put_Line (Count'First'Image & Order'First'Image & Order'Last'Image
             & Level'First'Image & Level'Last'Image);
   Put_Line (Next (Level'First)'Image & Next (Order'First)'Image);
   Put_Line (Values'Image);
   Put_Line (Part'First'Image & Part'Last'Image);
   for L in Level loop
      if L = Level'First or else L = Level'Last then
         Put (Values (L)'Image);
      end if;
   end loop;
   New_Line;
end Derived_Bounds;
