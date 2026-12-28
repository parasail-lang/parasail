--  Ada.Strings.UTF_Encoding.Wide_Strings (RM A.4.11)

package Ada.Strings.UTF_Encoding.Wide_Strings is
   pragma Pure;

   --  Encoding / decoding between Wide_String and various encoding schemes

   function Encode
     (Item          : Wide_String;
      Output_Scheme : Encoding_Scheme;
      Output_BOM    : Boolean := False) return UTF_String;
   function Encode
     (Item       : Wide_String;
      Output_BOM : Boolean := False) return UTF_8_String;
   function Encode
     (Item       : Wide_String;
      Output_BOM : Boolean := False) return UTF_16_Wide_String;

   function Decode
     (Item         : UTF_String;
      Input_Scheme : Encoding_Scheme) return Wide_String;
   function Decode (Item : UTF_8_String) return Wide_String;
   function Decode (Item : UTF_16_Wide_String) return Wide_String;

   --  With Substitute in place of a character that is not in Wide_Character

   function Decode
     (Item         : UTF_String;
      Input_Scheme : Encoding_Scheme;
      Substitute   : Wide_Character) return Wide_String;
   function Decode
     (Item       : UTF_8_String;
      Substitute : Wide_Character) return Wide_String;
   function Decode
     (Item       : UTF_16_Wide_String;
      Substitute : Wide_Character) return Wide_String;

end Ada.Strings.UTF_Encoding.Wide_Strings;
