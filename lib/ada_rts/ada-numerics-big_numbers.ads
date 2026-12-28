--  Ada.Numerics.Big_Numbers (RM A.5.5)

package Ada.Numerics.Big_Numbers
  with Nonblocking, Global => in out synchronized
is
   pragma Pure;

   subtype Field is Integer range 0 .. 255;
   subtype Number_Base is Integer range 2 .. 16;

end Ada.Numerics.Big_Numbers;
