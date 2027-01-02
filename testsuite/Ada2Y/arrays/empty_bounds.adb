--  The bounds of "[]", RM 4.3.3 (26.1/5), and those of rows
with Ada.Text_IO; use Ada.Text_IO;
procedure Empty_Bounds is
   type Color is (Red, Green, Blue);
   subtype Cold is Color range Green .. Blue;
   type Level is range -3 .. 3;
   type Byte is mod 256;
   type By_Color is array (Color range <>) of Integer;
   type By_Cold is array (Cold range <>) of Integer;
   type By_Level is array (Level range <>) of Integer;
   type By_Byte is array (Byte range <>) of Integer;
   type Grid is array (Positive range <>, Character range <>) of Integer;

   S : constant String := [];
   C : constant By_Cold := [];
   L : constant By_Level := [];
   F : constant String (5 .. 4) := [];
   G : Grid (1 .. 2, 'c' .. 'e') := (others => (others => 1));

   procedure Show (X : Grid) is
   begin
      Put_Line (X'First (2) & X'Last (2) & X'Length (2)'Image);
      for I in X'Range (1) loop
         for J in X'Range (2) loop
            Put (X (I, J)'Image & J);
         end loop;
      end loop;
      New_Line;
   end Show;
begin
   Put_Line (S'First'Image & S'Last'Image);
   Put_Line (C'First'Image & " " & C'Last'Image);
   Put_Line (L'First'Image & L'Last'Image);
   Put_Line (F'First'Image & F'Last'Image);
   Show (G);
   G (2, 'd') := 7;
   Show (G);
   begin
      declare
         X : constant By_Color := [];
      begin
         Put_Line ("Wrong" & X'Length'Image);
      end;
   exception
      when Constraint_Error => Put_Line ("Red has no predecessor");
   end;
   begin
      declare
         X : constant By_Byte := [];
      begin
         Put_Line ("Wrong" & X'Length'Image);
      end;
   exception
      when Constraint_Error => Put_Line ("0 has no predecessor");
   end;
end Empty_Bounds;
