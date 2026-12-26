with Ada.Text_IO; use Ada.Text_IO;
with Ada.Strings.Bounded; with Ada.Strings;
procedure Bounded_Strings is
   package B10 is new Ada.Strings.Bounded.Generic_Bounded_Length (10); use B10;
   A, B : Bounded_String;
begin
   A := To_Bounded_String ("hello"); B := A & " w";
   Put_Line (To_String (B) & Integer'Image (Length (B))
     & Boolean'Image (A = B) & Boolean'Image (A < B));
   begin Append (B, "too long");
   exception when Ada.Strings.Length_Error => Put_Line ("LE");
   end;
   Append (B, "too long", Ada.Strings.Right);
   Put_Line (To_String (B));
   Append (B, "12", Ada.Strings.Left);
   Put_Line (To_String (B));
   Put_Line (Integer'Image (Index (B, "o"))
     & To_String (Replace_Slice (B, 1, 3, "Z")) & To_String (3 * "ab")
     & Integer'Image (Max_Length));
end Bounded_Strings;
