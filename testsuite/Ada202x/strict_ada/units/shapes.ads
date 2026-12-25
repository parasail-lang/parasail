--  The use clause applies to the body and the children too
WITH Report; USE REPORT;
package Shapes is
   type Kind is (Circle, SQUARE);
   Count : INTEGER := 0;
   PROCEDURE Show (K : in KIND);
   function Twice (N : Integer) return Integer is (2 * N);
end SHAPES;
