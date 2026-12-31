--  Sizes of the results of functions and of other expressions

with Ada.Text_IO; use Ada.Text_IO;
procedure Function_Sizes is
   type Big is record S : String (1 .. 200) := (others => ' '); end record;
   type P is access all Big;
   type A is array (1 .. 3) of Big;
   function F return Big is (S => (others => 'a'));
   function G (I : Integer) return P is (new Big);
   function H return A is (others => F);
   function S (N : Natural) return String is (1 .. N => 'x');
   function "+" (L, R : Big) return Big is (L);
   type T is tagged record B : Big; end record;
   X : T; Y : P := new Big; B : Big;
begin
   Put_Line (F'Size'Image);
   Put_Line (Big'(F)'Size'Image);
   Put_Line (G (1).all'Size'Image);
   Put_Line (G (1).S'Size'Image);
   Put_Line (H'Size'Image);
   Put_Line (H (2)'Size'Image);
   Put_Line (S (5)'Size'Image);
   Put_Line (Y.all'Size'Image & Y.S'Size'Image);
   Put_Line (Big'(B + B)'Size'Image);
   Put_Line (Big (B)'Size'Image);
end Function_Sizes;
