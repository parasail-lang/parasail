with Ada.Strings.Equal_Case_Insensitive;
function Ada.Strings.Unbounded.Equal_Case_Insensitive
  (Left, Right : Unbounded_String) return Boolean is
begin
   return Ada.Strings.Equal_Case_Insensitive
     (To_String (Left), To_String (Right));
end Ada.Strings.Unbounded.Equal_Case_Insensitive;
