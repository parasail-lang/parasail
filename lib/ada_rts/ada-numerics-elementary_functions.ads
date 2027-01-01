--  Ada.Numerics.Elementary_Functions (RM A.5.1)

with Ada.Numerics.Generic_Elementary_Functions;
package Ada.Numerics.Elementary_Functions is
  new Ada.Numerics.Generic_Elementary_Functions (Float)
  with Pure;
