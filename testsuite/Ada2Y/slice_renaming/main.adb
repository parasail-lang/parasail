--  Renaming of slices of variables and of named numbers (RM 8.5.1)
with Ada.Text_IO; use Ada.Text_IO;
procedure Main is
   subtype Small is Integer range 2 .. 3;

   package Pkg is
      Text : String (1 .. 6) := "abcdef";
      Part : String renames Text (3 .. 5);
   end Pkg;

   generic
      type Item is private;
      type Items is array (Positive range <>) of Item;
      Data : in out Items;
   procedure Fill (Value : Item);

   procedure Fill (Value : Item) is
      First_Two : Items renames Data (Data'First .. Data'First + 1);
   begin
      First_Two := (others => Value);
   end Fill;

   procedure Swap (X, Y : in out Character) is
      Old : constant Character := X;
   begin
      X := Y;
      Y := Old;
   end Swap;

   type Point is record
      X, Y : Integer;
   end record;
   type Points is array (Integer range <>) of Point;
   type Text_Access is access String;

   V : String (1 .. 6) := "abcdef";
   S : String renames V (2 .. 4);
   T : String renames S (3 .. 4);
   P : Points (-2 .. 2) := (others => (1, 2));
   Q : Points renames P (-1 .. 0);
   A : constant Text_Access := new String'("by access");
   B renames A (4 .. 9);

   procedure Fill_Part is new Fill (Character, String, Pkg.Part);
   procedure Fill_Slice is new Fill (Character, String, V (4 .. 6));

   N : constant := 3;
   K renames N;
   type Mod_K is mod K;
begin
   Put_Line (S & S'First'Image & S'Last'Image & " " & T);
   S (2) := 'X';
   T (4) := 'Y';
   Put_Line (V & " " & S & " " & T);
   Swap (S (2), S (4));
   Put_Line (V);
   S := T & "!";
   Put_Line (V);
   S (2 .. 3) := (others => '-');
   Put_Line (V);
   V (Small) := "ok";
   Put_Line (S & " " & V (Small) & " " & S (Small));
   for C of S loop
      C := Character'Succ (C);
   end loop;
   Put_Line (V);
   Q (0).Y := 7;
   Q (-1) := (X => 8, Y => 9);
   for R of P loop
      Put (R.X'Image & R.Y'Image & ";");
   end loop;
   New_Line;
   B := "ACCESS";
   Put_Line (A.all);
   Pkg.Part := "XYZ";
   Put_Line (Pkg.Text);
   Fill_Part ('+');
   Put_Line (Pkg.Text);
   Fill_Slice ('=');
   Put_Line (V & " " & S);
   begin
      S (K + 2) := '?';
   exception
      when Constraint_Error =>
         Put_Line ("index outside the slice");
   end;
   begin
      V (2 .. 4) (K + 2) := '?';
   exception
      when Constraint_Error =>
         Put_Line ("index outside the slice");
   end;
   Put_Line (V & Mod_K'Last'Image);
end Main;
