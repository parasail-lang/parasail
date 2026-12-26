generic
   type T is private;
   with function "+" (A, B : T) return T;
   Zero : T;
package Sums is
   function Three (X, Y, Z : T) return T;
   function Is_Zero (X : T) return Boolean;
end Sums;
