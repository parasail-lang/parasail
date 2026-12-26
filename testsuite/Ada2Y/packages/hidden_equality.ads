package Hidden_Equality is
   type T is private;
   function Make (X, Y : Integer) return T;
private
   type T is record X, Y : Integer; end record;
   function "=" (L, R : T) return Boolean;
end Hidden_Equality;
