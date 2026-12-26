with Ada.Text_IO; use Ada.Text_IO;
with Ada.Strings; use Ada.Strings;
with Ada.Strings.Fixed; use Ada.Strings.Fixed;
with Ada.Strings.Maps; use Ada.Strings.Maps;
with Ada.Strings.Maps.Constants; use Ada.Strings.Maps.Constants;
with Ada.Characters.Handling;
procedure Fixed_Strings is
   S : String (3 .. 12) := "abcabcabcd";
   F : Positive; L : Natural;
   procedure Show (X : String) is
   begin Put_Line
     ("[" & X & "]" & Integer'Image (X'First) & Integer'Image (X'Last));
   end Show;
begin
   Put_Line (Integer'Image (Index (S, "ca"))
     & Integer'Image (Index (S, "ca", Backward))
     & Integer'Image (Index (S, "zz")) & Integer'Image (Index (S, "abc", 4)));
   Put_Line (Integer'Image
     (Index (S, "AB", Forward, Ada.Characters.Handling.To_Upper'Access))
     & Integer'Image (Index (S, "ABC", Mapping => Upper_Case_Map)));
   Put_Line (Integer'Image (Index (S, To_Set ("cd")))
     & Integer'Image (Index (S, To_Set ("cd"), Outside, Backward))
     & Integer'Image (Index_Non_Blank ("  x ")));
   Put_Line (Integer'Image (Ada.Strings.Fixed.Count (S, "abc"))
     & Integer'Image (Ada.Strings.Fixed.Count (S, To_Set ('a'))));
   Find_Token ("  hello world", Letter_Set, Inside, F, L);
   Put_Line (Integer'Image (F) & Integer'Image (L));
   Show (Translate (S, Upper_Case_Map));
   Show (Replace_Slice (S, 4, 5, "XYZ"));
   Show (Insert (S, 5, "--"));
   Show (Overwrite (S, 11, "1234"));
   Show (Delete (S, 4, 8));
   Show (Trim ("  both  ", Both));
   Show (Trim ("  both  ", Left));
   Show (Trim ("xxabyy", To_Set ('x'), To_Set ('y')));
   Show (Head ("abc", 5, '*'));
   Show (Tail ("abc", 5));
   Show (Head ("abcdef", 2));
   Show (Tail ("abcdef", 2));
   Show (3 * 'x');
   Show (3 * "ab");
   Move ("xyz", S, Justify => Right, Pad => '.');
   Show (S);
   Move ("xyz", S, Justify => Center, Pad => '.');
   Show (S);
   begin Move ("much too long string", S);
   exception when Length_Error => Put_Line ("LE");
   end;
   Move ("much too long string", S, Drop => Left);
   Show (S);
   Delete (S, 3, 5);
   Show (S);
   Insert (S, 3, "ab");
   Show (S);
   begin Put_Line (Integer'Image (Index (S, "")));
   exception when Pattern_Error => Put_Line ("PE");
   end;
   Show (To_Sequence (Decimal_Digit_Set or To_Set ("xyz")));
   Show (To_Domain (To_Mapping ("ab", "ba")));
   Put_Line (Boolean'Image (Lower_Set <= Letter_Set)
     & Integer'Image (To_Ranges (Hexadecimal_Digit_Set)'Length));
end Fixed_Strings;
