--  Ada.Characters.Conversions (RM A.3.4)

package Ada.Characters.Conversions is
   pragma Pure;

   function Is_Character (Item : in Wide_Character) return Boolean;
   function Is_String (Item : in Wide_String) return Boolean;
   function Is_Character (Item : in Wide_Wide_Character) return Boolean;
   function Is_String (Item : in Wide_Wide_String) return Boolean;
   function Is_Wide_Character (Item : in Wide_Wide_Character) return Boolean;
   function Is_Wide_String (Item : in Wide_Wide_String) return Boolean;

   function To_Wide_Character (Item : in Character)
     return Wide_Character;
   function To_Wide_String (Item : in String)
     return Wide_String;
   function To_Wide_Wide_Character (Item : in Character)
     return Wide_Wide_Character;
   function To_Wide_Wide_String (Item : in String)
     return Wide_Wide_String;
   function To_Character
     (Item : in Wide_Character; Substitute : in Character := ' ')
      return Character;
   function To_String
     (Item : in Wide_String; Substitute : in Character := ' ')
      return String;
   function To_Wide_Wide_Character (Item : in Wide_Character)
     return Wide_Wide_Character;
   function To_Wide_Wide_String (Item : in Wide_String)
     return Wide_Wide_String;
   function To_Character
     (Item : in Wide_Wide_Character; Substitute : in Character := ' ')
      return Character;
   function To_String
     (Item : in Wide_Wide_String; Substitute : in Character := ' ')
      return String;
   function To_Wide_Character
     (Item : in Wide_Wide_Character; Substitute : in Wide_Character := ' ')
      return Wide_Character;
   function To_Wide_String
     (Item : in Wide_Wide_String; Substitute : in Wide_Character := ' ')
      return Wide_String;

end Ada.Characters.Conversions;
