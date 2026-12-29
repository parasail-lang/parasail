package body Ada.Numerics.Big_Numbers.Big_Integers.Values is

   function Value_Of (Arg : Big_Integer)
     return A2X.Core.Univ_Integer.Univ_Integer is
     (Val (Arg));

   function To_Big_Integer (Arg : A2X.Core.Univ_Integer.Univ_Integer)
     return Big_Integer is
     (Value => Arg);

end Ada.Numerics.Big_Numbers.Big_Integers.Values;
