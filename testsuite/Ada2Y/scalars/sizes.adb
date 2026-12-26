--  Size attributes

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Streams;
procedure Sizes is
   type Byte is mod 2 ** 8; type W is mod 65536; type R is range -99 .. 99;
   type E is (A, B, C); type N is new Integer range 0 .. 9;
   subtype Sm is N range 0 .. 3;
   X : R; type Ar is array (1 .. 10) of Byte;
begin
   Put_Line (Byte'Size'Image & W'Size'Image & R'Size'Image & E'Size'Image & N'Size'Image & Sm'Size'Image);
   Put_Line (Boolean'Size'Image & Character'Size'Image);
   Put_Line (X'Size'Image & Ar'Size'Image & Ar'Component_Size'Image & E'Object_Size'Image);
   Put_Line (Byte'Stream_Size'Image & R'Stream_Size'Image & W'Stream_Size'Image & Ada.Streams.Stream_Element'Size'Image);
end Sizes;
