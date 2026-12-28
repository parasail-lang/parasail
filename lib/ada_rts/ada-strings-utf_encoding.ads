--  Ada.Strings.UTF_Encoding (RM A.4.11)

package Ada.Strings.UTF_Encoding is
   pragma Pure;

   --  Declarations common to the string encoding packages

   type Encoding_Scheme is (UTF_8, UTF_16BE, UTF_16LE);

   subtype UTF_String is String;
   subtype UTF_8_String is String;
   subtype UTF_16_Wide_String is Wide_String;

   Encoding_Error : exception;

   BOM_8    : constant UTF_8_String :=
     Character'Val (16#EF#) & Character'Val (16#BB#) & Character'Val (16#BF#);

   BOM_16BE : constant UTF_String :=
     Character'Val (16#FE#) & Character'Val (16#FF#);

   BOM_16LE : constant UTF_String :=
     Character'Val (16#FF#) & Character'Val (16#FE#);

   BOM_16   : constant UTF_16_Wide_String :=
     (1 => Wide_Character'Val (16#FEFF#));

   function Encoding
     (Item    : UTF_String;
      Default : Encoding_Scheme := UTF_8) return Encoding_Scheme;

private

   --  The child units convert by way of a string of unencoded characters

   function To_UTF
     (Item : Wide_Wide_String; Scheme : Encoding_Scheme; BOM : Boolean)
      return UTF_String;
   function To_UTF_16
     (Item : Wide_Wide_String; BOM : Boolean) return UTF_16_Wide_String;
   --  Raise Encoding_Error for a surrogate, and above 16#10FFFF#

   function From_UTF
     (Item : UTF_String; Scheme : Encoding_Scheme) return Wide_Wide_String;
   function From_UTF_16 (Item : UTF_16_Wide_String) return Wide_Wide_String;
   --  The lower bound of the result is 1.  Skip the matching BOM; raise
   --  Encoding_Error for another one, and for an invalid sequence.

end Ada.Strings.UTF_Encoding;
