--  Interfaces.C and Interfaces.C.Strings

with Ada.Text_IO; use Ada.Text_IO;
with Interfaces.C; use Interfaces.C;
with Interfaces.C.Strings; use Interfaces.C.Strings;
procedure C_Strings is
   A : constant char_array := To_C ("hello");
   P : chars_ptr := New_String ("world");
   S : String (1 .. 8) := (others => '.');
   N : Natural;
   T : char_array (0 .. 9);
   C : size_t;
begin
   Put_Line (To_Ada (A) & size_t'Image (A'Length) & size_t'Image (A'Last));
   Put_Line (Value (P) & size_t'Image (Strlen (P)));
   Update (P, 1, String'("OR"));
   Put_Line (Value (P) & "|" & Value (P, 3));
   To_Ada (A, S, N);
   Put_Line (S & N'Image);
   To_C ("xyz", T, C);
   Put_Line (C'Image & " " & To_Ada (T));
   Put_Line (Boolean'Image (Is_Nul_Terminated (char_array'(To_C ("a", False)))));
   Put_Line (int'Image (int'Last) & unsigned_char'Image (unsigned_char'Last));
   begin
      Put_Line (To_Ada (To_C ("a", False)));
   exception
      when Terminator_Error => Put_Line ("terminator");
   end;
   Free (P);
   begin
      Put_Line (Value (P));
   exception
      when Dereference_Error => Put_Line ("dereference");
   end;
end C_Strings;
