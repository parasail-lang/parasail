--  Unbounded strings in streams

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Memory_Streams; use Memory_Streams;
procedure Unbounded is
   type Arr is array (1 .. 3) of Unbounded_String;
   type Fix is delta 0.125 range 0.0 .. 255.0;
   S : aliased Memory_Stream (1000);
   U, V : Unbounded_String; A : Arr := (others => To_Unbounded_String ("abc")); B : Arr; F : Fix;
begin
   Fix'Write (S'Access, 123.5); Fix'Read (S'Access, F); Put_Line (F'Image);
   U := To_Unbounded_String ("hello");
   Unbounded_String'Write (S'Access, U); Unbounded_String'Read (S'Access, V);
   Put_Line (To_String (V));
   Arr'Write (S'Access, A); Arr'Read (S'Access, B); Put_Line (To_String (B (2)));
   Unbounded_String'Output (S'Access, U); Put_Line (To_String (Unbounded_String'Input (S'Access)));
end Unbounded;
