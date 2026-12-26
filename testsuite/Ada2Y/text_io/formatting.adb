--  Formatted output, files, and reading back
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Integer_Text_IO; use Ada.Integer_Text_IO;
with Ada.Float_Text_IO; use Ada.Float_Text_IO;
with Ada.Strings.Fixed; use Ada.Strings.Fixed;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Characters.Handling; use Ada.Characters.Handling;
procedure Formatting is
   type Color is (Red, Green, Blue);
   package Color_IO is new Enumeration_IO (Color);
   File : File_Type;
   Line : String (1 .. 40);
   Last : Natural;
   N : Integer;
   X : Float;
   U : Unbounded_String;
begin
   Put (42, Width => 6);
   Put (-7, Width => 1);
   Put (255, Width => 8, Base => 16);
   New_Line;
   Put (3.14159, Fore => 3, Aft => 2, Exp => 0);
   Put (1234.5, Fore => 1, Aft => 3, Exp => 2);
   New_Line;
   Color_IO.Put (Green, Width => 8, Set => Lower_Case);
   Put_Line ("|");
   Put ("a");
   Set_Col (10);
   Put_Line ("b");
   Put_Line (3 * "ab" & Trim ("  x ", Ada.Strings.Both)
             & Head ("abc", 5, '.') & Tail ("abc", 2)
             & Index ("hello", "l")'Image & To_Upper ("mixed Case"));

   Create (File, Out_File, "formatting.tmp");
   Put_Line (File, "first line");
   Put (File, 12);
   Put (File, " 2.5 ");
   New_Line (File);
   Put_Line (File, "blue");
   Close (File);

   Open (File, In_File, "formatting.tmp");
   Get_Line (File, Line, Last);
   Put_Line (Line (1 .. Last) & Last'Image);
   Get (File, N);
   Get (File, X);
   Put_Line (N'Image & Boolean'Image (X = 2.5));
   Skip_Line (File);
   declare
      C : Color;
   begin
      Color_IO.Get (File, C);
      Put_Line (C'Image);
   end;
   Skip_Line (File);
   Put_Line (End_Of_File (File)'Image);
   begin
      Get_Line (File, Line, Last);
   exception
      when End_Error => Put_Line ("no more");
   end;
   Delete (File);
   for I in 1 .. 5 loop
      Append (U, Character'Val (Character'Pos ('a') + I));
   end loop;
   Put_Line (To_String (U) & Length (U)'Image & Element (U, 2)
             & Slice (U, 2, 3));
end Formatting;
