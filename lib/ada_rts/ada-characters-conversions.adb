package body Ada.Characters.Conversions is

   function Is_Character (Item : in Wide_Character) return Boolean is
     (Wide_Character'Pos (Item) <= 255);

   function Is_String (Item : in Wide_String) return Boolean is
     (for all I in Item'Range => Is_Character (Item (I)));

   function Is_Character (Item : in Wide_Wide_Character) return Boolean is
     (Wide_Wide_Character'Pos (Item) <= 255);

   function Is_String (Item : in Wide_Wide_String) return Boolean is
     (for all I in Item'Range => Is_Character (Item (I)));

   function Is_Wide_Character (Item : in Wide_Wide_Character) return Boolean is
     (Wide_Wide_Character'Pos (Item) <= 65535);

   function Is_Wide_String (Item : in Wide_Wide_String) return Boolean is
     (for all I in Item'Range => Is_Wide_Character (Item (I)));

   function To_Wide_Character (Item : in Character)
     return Wide_Character is
     (Wide_Character'Val (Character'Pos (Item)));

   function To_Wide_String (Item : in String)
     return Wide_String
   is
      Result : Wide_String (1 .. Item'Length);
   begin
      for I in Result'Range loop
         Result (I) :=
           To_Wide_Character (Item (Item'First + (I - 1)));
      end loop;
      return Result;
   end To_Wide_String;

   function To_Wide_Wide_Character (Item : in Character)
     return Wide_Wide_Character is
     (Wide_Wide_Character'Val (Character'Pos (Item)));

   function To_Wide_Wide_String (Item : in String)
     return Wide_Wide_String
   is
      Result : Wide_Wide_String (1 .. Item'Length);
   begin
      for I in Result'Range loop
         Result (I) :=
           To_Wide_Wide_Character (Item (Item'First + (I - 1)));
      end loop;
      return Result;
   end To_Wide_Wide_String;

   function To_Character
     (Item : in Wide_Character; Substitute : in Character := ' ')
      return Character is
     (if Is_Character (Item) then Character'Val (Wide_Character'Pos (Item))
      else Substitute);

   function To_String
     (Item : in Wide_String; Substitute : in Character := ' ')
      return String
   is
      Result : String (1 .. Item'Length);
   begin
      for I in Result'Range loop
         Result (I) :=
           To_Character (Item (Item'First + (I - 1)), Substitute);
      end loop;
      return Result;
   end To_String;

   function To_Wide_Wide_Character (Item : in Wide_Character)
     return Wide_Wide_Character is
     (Wide_Wide_Character'Val (Wide_Character'Pos (Item)));

   function To_Wide_Wide_String (Item : in Wide_String)
     return Wide_Wide_String
   is
      Result : Wide_Wide_String (1 .. Item'Length);
   begin
      for I in Result'Range loop
         Result (I) :=
           To_Wide_Wide_Character (Item (Item'First + (I - 1)));
      end loop;
      return Result;
   end To_Wide_Wide_String;

   function To_Character
     (Item : in Wide_Wide_Character; Substitute : in Character := ' ')
      return Character is
     (if Is_Character (Item) then Character'Val (Wide_Wide_Character'Pos (Item))
      else Substitute);

   function To_String
     (Item : in Wide_Wide_String; Substitute : in Character := ' ')
      return String
   is
      Result : String (1 .. Item'Length);
   begin
      for I in Result'Range loop
         Result (I) :=
           To_Character (Item (Item'First + (I - 1)), Substitute);
      end loop;
      return Result;
   end To_String;

   function To_Wide_Character
     (Item : in Wide_Wide_Character; Substitute : in Wide_Character := ' ')
      return Wide_Character is
     (if Is_Wide_Character (Item) then Wide_Character'Val (Wide_Wide_Character'Pos (Item))
      else Substitute);

   function To_Wide_String
     (Item : in Wide_Wide_String; Substitute : in Wide_Character := ' ')
      return Wide_String
   is
      Result : Wide_String (1 .. Item'Length);
   begin
      for I in Result'Range loop
         Result (I) :=
           To_Wide_Character (Item (Item'First + (I - 1)), Substitute);
      end loop;
      return Result;
   end To_Wide_String;

end Ada.Characters.Conversions;
