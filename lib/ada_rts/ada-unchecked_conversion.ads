--  Ada.Unchecked_Conversion (RM 13.9)

generic
   type Source (<>) is limited private;
   type Target (<>) is limited private;
function Ada.Unchecked_Conversion (S : Source) return Target;
pragma Pure (Ada.Unchecked_Conversion);
