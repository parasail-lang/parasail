--  Ada.Containers.Generic_Sort (RM A.18.26)

generic
   type Index_Type is (<>);
   with function Before (Left, Right : Index_Type) return Boolean;
   with procedure Swap (Left, Right : Index_Type);
procedure Ada.Containers.Generic_Sort (First, Last : Index_Type'Base)
  with Nonblocking;
pragma Pure (Ada.Containers.Generic_Sort);
