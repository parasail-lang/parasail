--  Interfaces.C (RM B.3)
--  There is no foreign code to call, so only the types and conversions
--  matter.

package Interfaces.C is
   pragma Pure;

   CHAR_BIT  : constant := 8;
   SCHAR_MIN : constant := -128;
   SCHAR_MAX : constant := 127;
   UCHAR_MAX : constant := 255;

   type int is range -2 ** 31 .. 2 ** 31 - 1;
   type short is range -2 ** 15 .. 2 ** 15 - 1;
   type long is range -(2 ** 63 - 1) .. 2 ** 63 - 1;
   type long_long is range -(2 ** 63 - 1) .. 2 ** 63 - 1;

   type signed_char is range SCHAR_MIN .. SCHAR_MAX;
   for signed_char'Size use CHAR_BIT;

   type unsigned is mod 2 ** 32;
   type unsigned_short is mod 2 ** 16;
   type unsigned_long is mod 2 ** 64;
   type unsigned_long_long is mod 2 ** 64;

   type unsigned_char is mod UCHAR_MAX + 1;
   for unsigned_char'Size use CHAR_BIT;

   subtype plain_char is unsigned_char;

   type ptrdiff_t is range -(2 ** 63 - 1) .. 2 ** 63 - 1;
   type size_t is mod 2 ** 64;

   type C_bool is new Boolean;

   type C_float is new Float;
   type double is new Long_Float;
   type long_double is new Long_Float;

   type char is new Character;
   nul : constant char := char'Val (0);

   function To_C (Item : Character) return char;
   function To_Ada (Item : char) return Character;

   type char_array is array (size_t range <>) of aliased char;

   function Is_Nul_Terminated (Item : char_array) return Boolean;

   function To_C
     (Item : String; Append_Nul : Boolean := True) return char_array;
   function To_Ada
     (Item : char_array; Trim_Nul : Boolean := True) return String;

   procedure To_C
     (Item       : String;
      Target     : out char_array;
      Count      : out size_t;
      Append_Nul : Boolean := True);
   procedure To_Ada
     (Item     : char_array;
      Target   : out String;
      Count    : out Natural;
      Trim_Nul : Boolean := True);

   type wchar_t is new Wide_Character;
   wide_nul : constant wchar_t := wchar_t'Val (0);

   function To_C (Item : Wide_Character) return wchar_t;
   function To_Ada (Item : wchar_t) return Wide_Character;

   type wchar_array is array (size_t range <>) of aliased wchar_t;

   function Is_Nul_Terminated (Item : wchar_array) return Boolean;

   function To_C
     (Item : Wide_String; Append_Nul : Boolean := True) return wchar_array;
   function To_Ada
     (Item : wchar_array; Trim_Nul : Boolean := True) return Wide_String;

   procedure To_C
     (Item       : Wide_String;
      Target     : out wchar_array;
      Count      : out size_t;
      Append_Nul : Boolean := True);
   procedure To_Ada
     (Item     : wchar_array;
      Target   : out Wide_String;
      Count    : out Natural;
      Trim_Nul : Boolean := True);

   type char16_t is new Wide_Character;
   char16_nul : constant char16_t := char16_t'Val (0);

   function To_C (Item : Wide_Character) return char16_t;
   function To_Ada (Item : char16_t) return Wide_Character;

   type char16_array is array (size_t range <>) of aliased char16_t;

   function Is_Nul_Terminated (Item : char16_array) return Boolean;

   function To_C
     (Item : Wide_String; Append_Nul : Boolean := True) return char16_array;
   function To_Ada
     (Item : char16_array; Trim_Nul : Boolean := True) return Wide_String;

   procedure To_C
     (Item       : Wide_String;
      Target     : out char16_array;
      Count      : out size_t;
      Append_Nul : Boolean := True);
   procedure To_Ada
     (Item     : char16_array;
      Target   : out Wide_String;
      Count    : out Natural;
      Trim_Nul : Boolean := True);

   type char32_t is new Wide_Wide_Character;
   char32_nul : constant char32_t := char32_t'Val (0);

   function To_C (Item : Wide_Wide_Character) return char32_t;
   function To_Ada (Item : char32_t) return Wide_Wide_Character;

   type char32_array is array (size_t range <>) of aliased char32_t;

   function Is_Nul_Terminated (Item : char32_array) return Boolean;

   function To_C
     (Item : Wide_Wide_String; Append_Nul : Boolean := True) return char32_array;
   function To_Ada
     (Item : char32_array; Trim_Nul : Boolean := True) return Wide_Wide_String;

   procedure To_C
     (Item       : Wide_Wide_String;
      Target     : out char32_array;
      Count      : out size_t;
      Append_Nul : Boolean := True);
   procedure To_Ada
     (Item     : char32_array;
      Target   : out Wide_Wide_String;
      Count    : out Natural;
      Trim_Nul : Boolean := True);
   Terminator_Error : exception;

end Interfaces.C;
