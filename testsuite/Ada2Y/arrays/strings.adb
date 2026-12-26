--  Strings: slices, concatenation, comparison, Ada.Strings.Fixed

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Strings.Fixed; use Ada.Strings.Fixed;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Characters.Handling; use Ada.Characters.Handling;
procedure Strings is
   S : String := "Hello, world";
   Greeting : constant String (1 .. 5) := S (1 .. 5);
   Line : String (1 .. 10) := (others => '.');
   U : Unbounded_String;

   function Rotated (S : String) return String is
     (if S = "" then "" else S (S'First + 1 .. S'Last) & S (S'First));

   function Is_Palindrome (S : String) return Boolean is
     (for all I in S'Range => S (I) = S (S'Last - I + S'First));
begin
   Put_Line (Greeting & "!" & S'Length'Image);
   S (8 .. 12) := "there";
   Put_Line (S);
   S (1) := 'J';
   Put_Line (S (1 .. 5) & '|' & S (8 .. 7) & '|');
   Line (3 .. 5) := "abc";
   Put_Line (Line);
   Put_Line (Rotated (Rotated ("rotate")));
   Put_Line (Boolean'Image (Is_Palindrome ("level")) & " "
             & Boolean'Image (Is_Palindrome ("levels")));
   Put_Line (Boolean'Image (String'("abc") < "abd") & " "
             & Boolean'Image (String'("Zoo") < "ant") & " "
             & Boolean'Image (String'("ab") < "abc"));
   Put_Line (Index (S, "there")'Image & Index (S, "xyz")'Image
             & Ada.Strings.Fixed.Count (S, "e")'Image);
   Put_Line ('[' & Trim ("  both ", Ada.Strings.Both) & ']'
             & '[' & Head ("ab", 4) & ']' & '[' & Tail ("abcdef", 2) & ']');
   Put_Line (To_Upper (S) & 3 * "ab" & "say ""hi""");
   for I in 1 .. 5 loop
      Append (U, I'Image);
      U := U & ",";
   end loop;
   Put_Line (To_String (U) & Length (U)'Image);
   Replace_Element (U, 1, '<');
   Put_Line (Slice (U, 1, 4) & Element (U, 5));
end Strings;
