package body Hidden_Equality is
   function "=" (L, R : T) return Boolean is begin return L.X = R.X; end "=";
   function Make (X, Y : Integer) return T is (X, Y);
end Hidden_Equality;
