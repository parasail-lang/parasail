--  Ada.Strings.UTF_Encoding.Wide_Strings (RM A.4.11)

package body Ada.Strings.UTF_Encoding.Wide_Strings is

   function Points (Item : Wide_String) return Wide_Wide_String is
      Result : Wide_Wide_String (1 .. Item'Length);
   begin
      for I in Result'Range loop
         Result (I) := Wide_Wide_Character'Val
           (Wide_Character'Pos (Item (Item'First + (I - 1))));
         if Wide_Wide_Character'Pos (Result (I)) >= 16#FFFE# then
            raise Encoding_Error with "invalid character";
         end if;
      end loop;
      return Result;
   end Points;

   function Text (Item : Wide_Wide_String) return Wide_String is
      Result : Wide_String (1 .. Item'Length);
      Pos    : Natural;
   begin
      for I in Result'Range loop
         Pos := Wide_Wide_Character'Pos (Item (I));
         if Pos > Wide_Character'Pos (Wide_Character'Last) then
            raise Encoding_Error with "not in Wide_Character";
         end if;
         Result (I) := Wide_Character'Val (Pos);
      end loop;
      return Result;
   end Text;

   function Text
     (Item : Wide_Wide_String; Substitute : Wide_Character) return Wide_String
   is
      Result : Wide_String (1 .. Item'Length);
      Pos    : Natural;
   begin
      for I in Result'Range loop
         Pos := Wide_Wide_Character'Pos (Item (I));
         Result (I) :=
           (if Pos > Wide_Character'Pos (Wide_Character'Last) then Substitute
            else Wide_Character'Val (Pos));
      end loop;
      return Result;
   end Text;

   function Encode
     (Item          : Wide_String;
      Output_Scheme : Encoding_Scheme;
      Output_BOM    : Boolean := False) return UTF_String is
     (To_UTF (Points (Item), Output_Scheme, Output_BOM));

   function Encode
     (Item       : Wide_String;
      Output_BOM : Boolean := False) return UTF_8_String is
     (To_UTF (Points (Item), UTF_8, Output_BOM));

   function Encode
     (Item       : Wide_String;
      Output_BOM : Boolean := False) return UTF_16_Wide_String is
     (To_UTF_16 (Points (Item), Output_BOM));

   function Decode
     (Item         : UTF_String;
      Input_Scheme : Encoding_Scheme) return Wide_String is
     (Text (From_UTF (Item, Input_Scheme)));

   function Decode (Item : UTF_8_String) return Wide_String is
     (Text (From_UTF (Item, UTF_8)));

   function Decode (Item : UTF_16_Wide_String) return Wide_String is
     (Text (From_UTF_16 (Item)));

   function Decode
     (Item         : UTF_String;
      Input_Scheme : Encoding_Scheme;
      Substitute   : Wide_Character) return Wide_String is
     (Text (From_UTF (Item, Input_Scheme), Substitute));

   function Decode
     (Item       : UTF_8_String;
      Substitute : Wide_Character) return Wide_String is
     (Text (From_UTF (Item, UTF_8), Substitute));

   function Decode
     (Item       : UTF_16_Wide_String;
      Substitute : Wide_Character) return Wide_String is
     (Text (From_UTF_16 (Item), Substitute));

end Ada.Strings.UTF_Encoding.Wide_Strings;
