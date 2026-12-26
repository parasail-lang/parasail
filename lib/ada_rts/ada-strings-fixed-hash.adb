with Ada.Strings.Hash;
function Ada.Strings.Fixed.Hash
  (Key : String) return Containers.Hash_Type is
begin
   return Ada.Strings.Hash (Key);
end Ada.Strings.Fixed.Hash;
