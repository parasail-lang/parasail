--  The name of a generic unit is not visible through an instance of it
with Ada.Text_IO; use Ada.Text_IO;
procedure Generic_Names is
   type Color is (Red, Blue);
   generic
      type T is private;
   package Gen is
      procedure Show;
   end Gen;
   package body Gen is
      procedure Show is
      begin
         Put_Line ("show");
      end Show;
   end Gen;
   package Holder is
      generic
         type T is private;
      package Inner is
         N : Integer := 3;
      end Inner;
   end Holder;
   use Holder;
   package C1 is new Enumeration_IO (Color);
   use C1;
   package G1 is new Gen (Color);
   use G1;
   package I1 is new Inner (Color);
   use I1;
begin
   declare
      package C2 is new Enumeration_IO (Color);
      use C2;
      package G2 is new Gen (Color);
      package I2 is new Inner (Color);
   begin
      C2.Put (Blue); New_Line;
      G2.Show;
      Put_Line (Integer'Image (I2.N));
   end;
end Generic_Names;
