with Ada.Characters.Handling;
with Ada.Strings.Hash;
function Ada.Strings.Hash_Case_Insensitive
  (Key : String) return Containers.Hash_Type is
begin
   return Ada.Strings.Hash (Ada.Characters.Handling.To_Lower (Key));
end Ada.Strings.Hash_Case_Insensitive;
