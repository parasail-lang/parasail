--  Input and output of numbers and enumeration values

with Ada.Text_IO;
use Ada.Text_IO;
procedure Numbers is
   type Color is (Red, Green, Blue);
   package Int_IO is new Integer_IO (Integer);
   use Int_IO;
   package Color_IO is new Enumeration_IO (Color);
   use Color_IO;
   type Small is range 1 .. 100;
   package Small_IO is new Ada.Text_IO.Integer_IO (Small);
   S : String (1 .. 8);
   N : Integer;
   L : Positive;
   C : Color;
   K : Small;
   F : File_Type;
begin
   Put (42);
   New_Line;
   Put (42, 5);
   Put (-7, Width => 1);
   Put (255, 0, 16);
   New_Line;
   Put (Green);
   Put (Blue, 6, Lower_Case);
   Put_Line ("|");
   Small_IO.Put (99);
   New_Line;
   Put (S, 123);
   Put_Line ("[" & S & "]");
   Put (S, 10, 2);
   Put_Line ("[" & S & "]");
   Get ("  -34 rest", N, L);
   Put (N, 0);
   Put (L, 3);
   New_Line;
   Get (" blue,", C, L);
   Put (C);
   Put (L, 3);
   New_Line;
   begin
      Small_IO.Get ("101", K, L);
   exception
      when Data_Error =>
         Put_Line ("data");
   end;
   begin
      Get ("mauve", C, L);
   exception
      when Data_Error =>
         Put_Line ("data");
   end;
   begin
      Get ("   ", N, L);
   exception
      when End_Error =>
         Put_Line ("end");
   end;
   begin
      Put (S, 123456789);
   exception
      when Layout_Error =>
         Put_Line ("layout");
   end;
   Create (F, Name => "Numbers.tmp");
   Put (F, 12, 4);
   Put (F, Red);
   New_Line (F);
   Put (F, 13);
   Close (F);
   Open (F, In_File, "Numbers.tmp");
   Get (F, N);
   Get (F, C);
   Put (N);
   Put (C);
   Get (F, N);
   Put (N);
   New_Line;
   Delete (F);
end Numbers;
