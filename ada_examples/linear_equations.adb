--  Solves equations exactly, with rational numbers, and approximately, with
--  floating point, using the same generic package.

with Ada.Text_IO; use Ada.Text_IO;
with Rationals; use Rationals;
with Gauss_Jordan;
procedure Linear_Equations is

   package Exact is new Gauss_Jordan (Rational, Zero, One);
   package Approximate is new Gauss_Jordan (Float, 0.0, 1.0);

   function R (N : Integer) return Rational is (N / 1);

   A : constant Exact.Matrix (1 .. 3, 1 .. 3) :=
     ((R (2), R (1), R (-1)),
      (R (-3), R (-1), R (2)),
      (R (-2), R (1), R (2)));
   B : constant Exact.Vector := (R (8), R (-11), R (-3));
   X : constant Exact.Vector := Exact.Solve (A, B);

   Hilbert : constant Exact.Matrix (1 .. 3, 1 .. 3) :=
     ((1 / 1, 1 / 2, 1 / 3), (1 / 2, 1 / 3, 1 / 4), (1 / 3, 1 / 4, 1 / 5));

   package Float_Text_IO is new Ada.Text_IO.Float_IO (Float);
begin
   Put ("x, y, z =");
   for V of X loop
      Put (" " & Image (V));
   end loop;
   New_Line;

   Put_Line ("The inverse of a Hilbert matrix:");
   declare
      Inv : constant Exact.Matrix := Exact.Inverse (Hilbert);
   begin
      for I in Inv'Range (1) loop
         for J in Inv'Range (2) loop
            Put (" " & Image (Inv (I, J)));
         end loop;
         New_Line;
      end loop;
   end;

   Put ("With floating point:");
   for V of Approximate.Solve (((4.0, 1.0), (1.0, 3.0)), (1.0, 2.0)) loop
      Float_Text_IO.Put (V, Fore => 2, Aft => 4, Exp => 0);
   end loop;
   New_Line;

   begin
      Put_Line (Image (Exact.Solve (((R (1), R (2)), (R (2), R (4))),
                                    (R (1), R (1))) (1)));
   exception
      when Exact.Singular =>
         Put_Line ("The last system has no unique solution");
   end;
end Linear_Equations;
