package body Sums is
   function Three (X, Y, Z : T) return T is
      R : T := Zero;
   begin
      R := R + X; R := R + Y; R := R + Z;
      return R;
   end Three;
   function Is_Zero (X : T) return Boolean is (X = Zero);
end Sums;
