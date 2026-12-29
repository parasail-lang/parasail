--  Images of private types that are completed by array types
with Ada.Text_IO; use Ada.Text_IO;
procedure Private_Arrays is
   package P is
      type Word is private;
      type Words is private;
      type Grid is private;
      function Make (S : String) return Word;
      function Make return Words;
      function Make return Grid;
      type Pair is record A, B : Word; G : Grid; end record;
   private
      type Word is new String (1 .. 3);
      type Words is array (1 .. 2) of Word;
      type Grid is array (1 .. 2, 1 .. 2) of Integer;
   end P;
   package body P is
      function Make (S : String) return Word is (Word (S));
      function Make return Words is (("abc", "def"));
      function Make return Grid is (((1, 2), (3, 4)));
   end P;
   use P;
   N : Word := Make ("xyz");
   M : Words := Make;
   Q : Pair := (N, N, Make);
begin
   Put_Line (N'Image);
   Put_Line (M'Image);
   Put_Line (Q'Image);
   Put_Line (Pair'Image (Q));
   Put_Line (Word'Image (Make ("uvw")));
end Private_Arrays;
