--  Ada.Containers (RM A.18.1)

package Ada.Containers is
   pragma Pure;

   type Hash_Type is mod 2**32;
   type Count_Type is range 0 .. 2**31 - 1;

   Capacity_Error : exception;

end Ada.Containers;
