--  Ada.Numerics.Complex_Types (RM G.1.1)

with Ada.Numerics.Generic_Complex_Types;

package Ada.Numerics.Complex_Types is
  new Ada.Numerics.Generic_Complex_Types (Float)
  with Pure;
