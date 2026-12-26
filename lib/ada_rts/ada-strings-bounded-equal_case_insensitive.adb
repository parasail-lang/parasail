with Ada.Strings.Equal_Case_Insensitive;
function Ada.Strings.Bounded.Equal_Case_Insensitive
  (Left, Right : Bounded.Bounded_String) return Boolean is
begin
   return Ada.Strings.Equal_Case_Insensitive
     (Bounded.To_String (Left), Bounded.To_String (Right));
end Ada.Strings.Bounded.Equal_Case_Insensitive;
