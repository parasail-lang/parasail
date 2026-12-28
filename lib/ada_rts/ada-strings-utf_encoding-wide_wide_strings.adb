--  Ada.Strings.UTF_Encoding.Wide_Wide_Strings (RM A.4.11)

package body Ada.Strings.UTF_Encoding.Wide_Wide_Strings is

   function Points (Item : Wide_Wide_String) return Wide_Wide_String is (Item);

   function Text (Item : Wide_Wide_String) return Wide_Wide_String is (Item);

   function Encode
     (Item          : Wide_Wide_String;
      Output_Scheme : Encoding_Scheme;
      Output_BOM    : Boolean := False) return UTF_String is
     (To_UTF (Points (Item), Output_Scheme, Output_BOM));

   function Encode
     (Item       : Wide_Wide_String;
      Output_BOM : Boolean := False) return UTF_8_String is
     (To_UTF (Points (Item), UTF_8, Output_BOM));

   function Encode
     (Item       : Wide_Wide_String;
      Output_BOM : Boolean := False) return UTF_16_Wide_String is
     (To_UTF_16 (Points (Item), Output_BOM));

   function Decode
     (Item         : UTF_String;
      Input_Scheme : Encoding_Scheme) return Wide_Wide_String is
     (Text (From_UTF (Item, Input_Scheme)));

   function Decode (Item : UTF_8_String) return Wide_Wide_String is
     (Text (From_UTF (Item, UTF_8)));

   function Decode (Item : UTF_16_Wide_String) return Wide_Wide_String is
     (Text (From_UTF_16 (Item)));

end Ada.Strings.UTF_Encoding.Wide_Wide_Strings;
