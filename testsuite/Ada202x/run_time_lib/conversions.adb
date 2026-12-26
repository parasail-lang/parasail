--  View conversions as parameters of mode out and in out

with Ada.Text_IO;
use Ada.Text_IO;
procedure Conversions is
   type T is range 1 .. 100;
   type U is new T range 1 .. 50;
   X : T := 5;
   Y : U := 6;
   N : Integer := 7;
   F : Float := 1.0;
   type G is new Float;
   H : G := 2.0;
   type R is record
      A : Integer;
   end record;
   type S is new R;
   V : S := (A => 3);
   type AR is array (1 .. 3) of Integer;
   Z : AR := (1, 2, 3);
   procedure Inc (P : in out T) is
   begin
      P := P + 1;
   end Inc;
   procedure Inc (P : in out Integer) is
   begin
      P := P + 1;
   end Inc;
   procedure IncF (P : in out Float) is
   begin
      P := P + 1.0;
   end IncF;
   procedure IncR (P : in out R) is
   begin
      P.A := P.A + 1;
   end IncR;
   procedure Set (P : out Positive) is
   begin
      P := 77;
   end Set;
begin
   Inc (T (Y));
   Inc (Integer (X));
   Inc (T (N));
   IncF (Float (H));
   IncR (R (V));
   Set (Positive (Z (2)));
   Set (Integer (N));
   Put_Line (X'Image & Y'Image & N'Image & H'Image & V.A'Image & Z (2)'Image);
end Conversions;
