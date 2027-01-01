--  Ada.Numerics.Complex_Elementary_Functions (RM G.1.2)

with Ada.Numerics.Complex_Types;
with Ada.Numerics.Generic_Complex_Elementary_Functions;

package Ada.Numerics.Complex_Elementary_Functions is
  new Ada.Numerics.Generic_Complex_Elementary_Functions
    (Ada.Numerics.Complex_Types)
  with Pure;
