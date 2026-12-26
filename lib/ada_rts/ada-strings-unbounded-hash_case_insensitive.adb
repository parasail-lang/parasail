with Ada.Strings.Hash_Case_Insensitive;
function Ada.Strings.Unbounded.Hash_Case_Insensitive
  (Key : Unbounded_String) return Containers.Hash_Type is
begin
   return Ada.Strings.Hash_Case_Insensitive (To_String (Key));
end Ada.Strings.Unbounded.Hash_Case_Insensitive;
