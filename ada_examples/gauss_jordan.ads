--  Solves systems of linear equations over any field, by Gauss-Jordan
--  elimination.  Compare with examples/gauss_jordan.psl.

generic
   type Element is private;
   Zero, One : Element;
   with function "-" (Left, Right : Element) return Element is <>;
   with function "*" (Left, Right : Element) return Element is <>;
   with function "/" (Left, Right : Element) return Element is <>;
package Gauss_Jordan is

   type Vector is array (Positive range <>) of Element;
   type Matrix is array (Positive range <>, Positive range <>) of Element;

   Singular : exception;

   function Solve (A : Matrix; B : Vector) return Vector
     with Pre => A'Length (1) = A'Length (2) and then A'Length (1) = B'Length;
   --  Return X such that A * X = B, or raise Singular

   function Inverse (A : Matrix) return Matrix
     with Pre => A'Length (1) = A'Length (2);

end Gauss_Jordan;
