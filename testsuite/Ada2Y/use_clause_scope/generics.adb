--  Use clauses in generic units, and where they are instantiated
with Ada.Text_IO; use Ada.Text_IO;
with Lp, Lq;
procedure Generics is
   generic
      use Lp;
      V : T := 4;
      W : Integer := X;
   package G is
      Z : Integer := Integer (V) + W + X;
      procedure Show;
   end G;

   package body G is
      procedure Show is
      begin
         Put_Line ("G:" & Z'Image & X'Image);
      end Show;
   end G;

   generic
      use Lp.Inner;
      with procedure Put (I : Integer);
   procedure Show_Y;

   procedure Show_Y is
   begin
      Put (Y);
   end Show_Y;

   procedure Put_Int (I : Integer) is
   begin
      Put_Line ("Show_Y:" & I'Image);
   end Put_Int;

   procedure Show is new Show_Y (Put_Int);

   use Lq;
   package I1 is new G;
   package I2 is new G (W => X);
begin
   I1.Show;
   I2.Show;
   Show;
end Generics;
