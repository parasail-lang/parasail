with Ada.Characters.Handling; use Ada.Characters.Handling;

package body Ada.Strings.Maps.Constants is

   function Is_In_Class (C : Character; Kind : Class) return Boolean is
     (case Kind is
         when Control           => Is_Control (C),
         when Graphic           => Is_Graphic (C),
         when Letter            => Is_Letter (C),
         when Lower             => Is_Lower (C),
         when Upper             => Is_Upper (C),
         when Basic             => Is_Basic (C),
         when Decimal_Digit     => Is_Digit (C),
         when Hexadecimal_Digit => Is_Hexadecimal_Digit (C),
         when Alphanumeric      => Is_Alphanumeric (C),
         when Special           => Is_Special (C),
         when ISO_646           => Is_ISO_646 (C));

   function Set_Of (Kind : Class) return Character_Set is
      Result : Character_Set;
   begin
      for C in Character loop
         Result.Table (C) := Is_In_Class (C, Kind);
      end loop;
      return Result;
   end Set_Of;

   function Lower_Map return Character_Mapping is
      Result : Character_Mapping;
   begin
      for C in Character loop
         Result.Offset (C) :=
           Character'Pos (To_Lower (C)) - Character'Pos (C);
      end loop;
      return Result;
   end Lower_Map;

   function Upper_Map return Character_Mapping is
      Result : Character_Mapping;
   begin
      for C in Character loop
         Result.Offset (C) :=
           Character'Pos (To_Upper (C)) - Character'Pos (C);
      end loop;
      return Result;
   end Upper_Map;

   function Basic_Mapping return Character_Mapping is
      Result : Character_Mapping;
   begin
      for C in Character loop
         Result.Offset (C) :=
           Character'Pos (To_Basic (C)) - Character'Pos (C);
      end loop;
      return Result;
   end Basic_Mapping;

end Ada.Strings.Maps.Constants;
