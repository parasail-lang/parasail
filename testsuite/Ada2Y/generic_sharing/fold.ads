generic
   type T is private;
   with function "+" (A, B : T) return T;
function Fold (X, Y, Z : T) return T;
