--  The body of a nested unit sees the full declaration
with Ada.Text_IO; use Ada.Text_IO;
procedure Generics is
   package Pkg is
      type T is private;
      function Make return T;
      generic
         N : Integer;
      package G is
         function Sum (X : T) return Integer;
      end G;
   private
      type T is record Count : Integer := 3; end record;
      function Make return T is ((Count => 4));
   end Pkg;
   package body Pkg is
      package body G is
         function Sum (X : T) return Integer is (X.Count + N);
      end G;
   end Pkg;
   package I is new Pkg.G (5);
begin
   Put_Line (Integer'Image (I.Sum (Pkg.Make)));
end Generics;
