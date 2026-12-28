--  Ada.Strings.UTF_Encoding.Strings (RM A.4.11)

package Ada.Strings.UTF_Encoding.Strings is
   pragma Pure;

   --  Encoding / decoding between String and various encoding schemes

   function Encode
     (Item          : String;
      Output_Scheme : Encoding_Scheme;
      Output_BOM    : Boolean := False) return UTF_String;
   function Encode
     (Item       : String;
      Output_BOM : Boolean := False) return UTF_8_String;
   function Encode
     (Item       : String;
      Output_BOM : Boolean := False) return UTF_16_Wide_String;

   function Decode
     (Item         : UTF_String;
      Input_Scheme : Encoding_Scheme) return String;
   function Decode (Item : UTF_8_String) return String;
   function Decode (Item : UTF_16_Wide_String) return String;

   --  With Substitute in place of a character that is not in Character

   function Decode
     (Item         : UTF_String;
      Input_Scheme : Encoding_Scheme;
      Substitute   : Character) return String;
   function Decode
     (Item       : UTF_8_String;
      Substitute : Character) return String;
   function Decode
     (Item       : UTF_16_Wide_String;
      Substitute : Character) return String;

end Ada.Strings.UTF_Encoding.Strings;
