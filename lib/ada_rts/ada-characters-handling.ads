--  Ada.Characters.Handling (RM A.3.2)

package Ada.Characters.Handling is
   pragma Pure;

   --  Character classification functions

   function Is_Control           (Item : in Character) return Boolean;
   function Is_Graphic           (Item : in Character) return Boolean;
   function Is_Letter            (Item : in Character) return Boolean;
   function Is_Lower             (Item : in Character) return Boolean;
   function Is_Upper             (Item : in Character) return Boolean;
   function Is_Basic             (Item : in Character) return Boolean;
   function Is_Digit             (Item : in Character) return Boolean;
   function Is_Decimal_Digit     (Item : in Character) return Boolean
     renames Is_Digit;
   function Is_Hexadecimal_Digit (Item : in Character) return Boolean;
   function Is_Alphanumeric      (Item : in Character) return Boolean;
   function Is_Special           (Item : in Character) return Boolean;
   function Is_Line_Terminator   (Item : in Character) return Boolean;
   function Is_Mark              (Item : in Character) return Boolean;
   function Is_Other_Format      (Item : in Character) return Boolean;
   function Is_Punctuation_Connector (Item : in Character) return Boolean;
   function Is_Space             (Item : in Character) return Boolean;
   function Is_NFKC              (Item : in Character) return Boolean;

   --  Conversion functions for Character and String

   function To_Lower (Item : in Character) return Character;
   function To_Upper (Item : in Character) return Character;
   function To_Basic (Item : in Character) return Character;

   function To_Lower (Item : in String) return String;
   function To_Upper (Item : in String) return String;
   function To_Basic (Item : in String) return String;

   --  Classifications of and conversions between Character and ISO 646

   subtype ISO_646 is Character range Character'Val (0) .. Character'Val (127);

   function Is_ISO_646 (Item : in Character) return Boolean;
   function Is_ISO_646 (Item : in String) return Boolean;

   function To_ISO_646
     (Item : in Character; Substitute : in ISO_646 := ' ') return ISO_646;
   function To_ISO_646
     (Item : in String; Substitute : in ISO_646 := ' ') return String;

end Ada.Characters.Handling;
