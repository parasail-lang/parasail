--  Ada.Strings.UTF_Encoding.Conversions (RM A.4.11)

package body Ada.Strings.UTF_Encoding.Conversions is

   function Convert
     (Item          : UTF_String;
      Input_Scheme  : Encoding_Scheme;
      Output_Scheme : Encoding_Scheme;
      Output_BOM    : Boolean := False) return UTF_String is
     (To_UTF (From_UTF (Item, Input_Scheme), Output_Scheme, Output_BOM));

   function Convert
     (Item          : UTF_String;
      Input_Scheme  : Encoding_Scheme;
      Output_BOM    : Boolean := False) return UTF_16_Wide_String is
     (To_UTF_16 (From_UTF (Item, Input_Scheme), Output_BOM));

   function Convert
     (Item          : UTF_8_String;
      Output_BOM    : Boolean := False) return UTF_16_Wide_String is
     (To_UTF_16 (From_UTF (Item, UTF_8), Output_BOM));

   function Convert
     (Item          : UTF_16_Wide_String;
      Output_Scheme : Encoding_Scheme;
      Output_BOM    : Boolean := False) return UTF_String is
     (To_UTF (From_UTF_16 (Item), Output_Scheme, Output_BOM));

   function Convert
     (Item          : UTF_16_Wide_String;
      Output_BOM    : Boolean := False) return UTF_8_String is
     (To_UTF (From_UTF_16 (Item), UTF_8, Output_BOM));

end Ada.Strings.UTF_Encoding.Conversions;
