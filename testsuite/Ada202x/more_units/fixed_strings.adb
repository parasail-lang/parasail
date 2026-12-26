--  Repetition in Ada.Strings.Fixed

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Strings.Fixed;
procedure Fixed_Strings is
   package ASF renames Ada.Strings.Fixed;
   A : constant String := "abc";
   function C (S : String) return String is (S);
begin
   if C (ASF."*" (3, A)) /= "abcabcabc" or C (ASF."*" (0, A)) /= "" then
      Put_Line ("bad");
   end if;
   Put_Line (ASF."*" (0, A) & "|" & ASF."*" (2, 'x'));
   if C (ASF."*" (0, A)) = "" then Put_Line ("ok"); end if;
end Fixed_Strings;
