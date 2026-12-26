--  Ada.Strings.Maps.Constants (RM A.4.6)

package Ada.Strings.Maps.Constants is
   pragma Preelaborate;

   Control_Set           : constant Character_Set;
   Graphic_Set           : constant Character_Set;
   Letter_Set            : constant Character_Set;
   Lower_Set             : constant Character_Set;
   Upper_Set             : constant Character_Set;
   Basic_Set             : constant Character_Set;
   Decimal_Digit_Set     : constant Character_Set;
   Hexadecimal_Digit_Set : constant Character_Set;
   Alphanumeric_Set      : constant Character_Set;
   Special_Set           : constant Character_Set;
   ISO_646_Set           : constant Character_Set;

   Lower_Case_Map : constant Character_Mapping;
   Upper_Case_Map : constant Character_Mapping;
   Basic_Map      : constant Character_Mapping;

private

   type Class is
     (Control, Graphic, Letter, Lower, Upper, Basic, Decimal_Digit,
      Hexadecimal_Digit, Alphanumeric, Special, ISO_646);

   function Set_Of (Kind : Class) return Character_Set;
   function Lower_Map return Character_Mapping;
   function Upper_Map return Character_Mapping;
   function Basic_Mapping return Character_Mapping;

   Control_Set           : constant Character_Set := Set_Of (Control);
   Graphic_Set           : constant Character_Set := Set_Of (Graphic);
   Letter_Set            : constant Character_Set := Set_Of (Letter);
   Lower_Set             : constant Character_Set := Set_Of (Lower);
   Upper_Set             : constant Character_Set := Set_Of (Upper);
   Basic_Set             : constant Character_Set := Set_Of (Basic);
   Decimal_Digit_Set     : constant Character_Set := Set_Of (Decimal_Digit);
   Hexadecimal_Digit_Set : constant Character_Set :=
     Set_Of (Hexadecimal_Digit);
   Alphanumeric_Set      : constant Character_Set := Set_Of (Alphanumeric);
   Special_Set           : constant Character_Set := Set_Of (Special);
   ISO_646_Set           : constant Character_Set := Set_Of (ISO_646);

   Lower_Case_Map : constant Character_Mapping := Lower_Map;
   Upper_Case_Map : constant Character_Mapping := Upper_Map;
   Basic_Map      : constant Character_Mapping := Basic_Mapping;

end Ada.Strings.Maps.Constants;
