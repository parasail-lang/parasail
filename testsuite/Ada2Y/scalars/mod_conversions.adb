--  The attribute Mod of values of different types (RM 3.5.4 (16.1/2))
with Ada.Text_IO; use Ada.Text_IO;
procedure Mod_Conversions is
   type Byte is mod 256;
   type Offset is range -10_000 .. 10_000;
   type Bytes is array (Offset range <>) of Byte;
   X : constant Bytes (-5 .. 294) := (others => 0);
   Y : String (1 .. 700);
   I : Integer := 300;
   J : Offset := -1;
   B : Byte := 250;
begin
   Put_Line (Byte'Mod (I)'Image & Byte'Mod (J)'Image & Byte'Mod (513)'Image);
   Put_Line (Byte'Mod (Integer (X'Length))'Image
             & Byte'Mod (Integer (Y'Length))'Image
             & Byte'Mod (Offset (Y'Length))'Image
             & Byte'Mod (Integer (1000))'Image
             & Byte'Mod (Integer (J))'Image);
   B := B + Byte'Mod (Integer (X'Length));
   Put_Line (B'Image);
   B := Byte'Mod (X'Length) + Byte'Mod (X'First) + Byte'Mod (Y'Last - 1);
   Put_Line (B'Image);
   B := Byte'Mod (Integer'(X'Length) + I) + Byte'Mod (Offset'Pos (J));
   Put_Line (B'Image);
end Mod_Conversions;
