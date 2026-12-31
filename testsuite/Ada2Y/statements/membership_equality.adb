--  The equality in membership tests: that of the user for a record type,
--  else the predefined one (RM 4.5.2 (28.1/5))

with Ada.Text_IO; use Ada.Text_IO;
procedure Membership_Equality is
   package P is
      type Number is range 0 .. 100;
      function "=" (L, R : Number) return Boolean is (True);

      type Color is (Red, Green, Blue);
      function "=" (L, R : Color) return Boolean is (True);

      type Vector is array (1 .. 2) of Integer;
      function "=" (L, R : Vector) return Boolean is (True);

      type Pair is record
         A, B : Integer;
      end record;
      function "=" (L, R : Pair) return Boolean is (L.A = R.A);

      type Hidden_Pair is private;
      function Make (A, B : Integer) return Hidden_Pair;
      function "=" (L, R : Hidden_Pair) return Boolean;

      type Hidden_Number is private;
      One, Two : constant Hidden_Number;
      function "=" (L, R : Hidden_Number) return Boolean;

      type Item is tagged record
         A, B : Integer;
      end record;
      function "=" (L, R : Item) return Boolean is (L.A = R.A);
   private
      type Hidden_Pair is new Pair;
      function Make (A, B : Integer) return Hidden_Pair is ((A, B));
      function "=" (L, R : Hidden_Pair) return Boolean is (L.A = R.A);
      type Hidden_Number is new Integer;
      One : constant Hidden_Number := 1;
      Two : constant Hidden_Number := 2;
      function "=" (L, R : Hidden_Number) return Boolean is (True);
   end P;
   use P;

   procedure Show (What : String; Value : Boolean) is
   begin
      Put_Line (What & ": " & Boolean'Image (Value));
   end Show;

   N : Number := 5;
   C : Color := Red;
   V : Vector := (1, 2);
   R : Pair := (1, 2);
   I : Item := (1, 2);
begin
   Show ("integer type", N in 6 | 7);
   Show ("integer type, equal", N in 5 | 7);
   Show ("operator", N = 6);
   Show ("not in", N not in 6);
   Show ("enumeration type", C in Green | Blue);
   Show ("array type", V in (3, 4));
   Show ("record type", R in (1, 5));
   Show ("record type, different", R in (2, 2));
   Show ("private type, record", Make (1, 2) in Make (1, 3));
   Show ("private type, integer", One in Two);
   Show ("tagged type", I in Item'(1, 5));
end Membership_Equality;
