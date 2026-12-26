--  The "=" that is declared for a record type is also used for components of
--  the type, and for a private type that the record type completes
with Ada.Text_IO; use Ada.Text_IO;
procedure Record_Equality is
   package P is
      type T is record X, Y : Integer; end record;
      function Old_Equal (L, R : T) return Boolean renames "=";
      function "=" (L, R : T) return Boolean is (L.X = R.X);
      type Hidden is private;
      function Make (X, Y : Integer) return Hidden;
   private
      type Hidden is record X, Y : Integer; end record;
      function "=" (L, R : Hidden) return Boolean is (L.Y = R.Y);
      function Make (X, Y : Integer) return Hidden is ((X, Y));
   end P;
   use P;
   type Pair is record A : T; B : Hidden; end record;
   type List is array (1 .. 2) of T;


   procedure Show (S : String; B : Boolean) is
   begin
      Put_Line (S & ": " & B'Image);
   end Show;
   P1 : constant Pair := ((1, 2), Make (3, 4));
   P2 : constant Pair := ((1, 5), Make (6, 4));
   P3 : constant Pair := ((1, 2), Make (3, 7));
begin
   Show ("The new one", T'(1, 2) = T'(1, 3));
   Show ("The predefined one", Old_Equal ((1, 2), (1, 3)));
   Show ("A private type", Make (1, 2) = Make (3, 2));
   Show ("Components", P1 = P2);
   Show ("Components that differ", P1 = P3);
   Show ("An array", List'((1, 2), (3, 4)) = List'((1, 3), (3, 5)));
   Show ("Another array", List'((1, 2), (3, 4)) /= List'((2, 2), (3, 4)));
end Record_Equality;
