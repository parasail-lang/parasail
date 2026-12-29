with Ada.Finalization;
package Arrays_Of_Controlled is
   --  The array types are declared in a library package, so they have an
   --  enclosing type as well as a parent type.
   type T is new Ada.Finalization.Controlled with record
      Id : Integer := 0;
   end record;
   overriding procedure Adjust (X : in out T);
   overriding procedure Finalize (X : in out T);

   type Vector is array (Positive range <>) of T;
   type Pair is array (1 .. 2) of T;
   type Holder is record
      V : Vector (1 .. 2);
      N : Integer := 0;
   end record;
   type Matrix is array (1 .. 2) of Pair;
end Arrays_Of_Controlled;
