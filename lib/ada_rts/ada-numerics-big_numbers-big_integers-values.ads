--  Ada.Numerics.Big_Numbers.Big_Integers.Values
--
--  This is specific to this implementation.  It gives Big_Reals access to the
--  value of a Big_Integer, which is private.

package Ada.Numerics.Big_Numbers.Big_Integers.Values is

   function Value_Of (Arg : Big_Integer)
     return A2X.Core.Univ_Integer.Univ_Integer;
   --  Return the value, or raise Program_Error if there is none

   function To_Big_Integer (Arg : A2X.Core.Univ_Integer.Univ_Integer)
     return Big_Integer;

end Ada.Numerics.Big_Numbers.Big_Integers.Values;
