with Ada.Text_IO; use Ada.Text_IO;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Strings.Hash; with Ada.Strings.Less_Case_Insensitive;
with Ada.Strings.Equal_Case_Insensitive;
procedure Unbounded_Strings is
   A, B : Unbounded_String; N : Natural := 0;
begin
   A := To_Unbounded_String ("hello"); B := A;
   Append (A, " world"); Append (A, '!'); Append (A, B);
   Put_Line (To_String (A) & Integer'Image (Length (A)) & To_String (B));
   Put_Line (To_String (B & "-" & A) & Boolean'Image (A = B)
     & Boolean'Image (B = "hello") & Boolean'Image (A > B));
   Put_Line (Integer'Image (Index (A, "wor")) & Element (A, 2)
     & Slice (A, 3, 6));
   Replace_Element (A, 1, 'J');
   Put_Line (To_String (A));
   Insert (A, 3, "<>");
   Put_Line (To_String (Delete (A, 1, 2)));
   Put_Line (To_String (3 * "ab") & To_String (Head (B, 7, '.')) & "|"
     & To_String (Trim (To_Unbounded_String ("  x "), Ada.Strings.Both))
     & "|");
   for I in 1 .. 200 loop Append (B, 'x');
   end loop;
   Put_Line (Integer'Image (Length (B)));
   Put_Line (Boolean'Image (Ada.Strings.Less_Case_Insensitive ("ABC", "abd"))
     & Boolean'Image (Ada.Strings.Equal_Case_Insensitive ("ABC", "abc")));
   B := Null_Unbounded_String;
   Put_Line ("[" & To_String (B) & "]" & Integer'Image (Length (B)));
end Unbounded_Strings;
