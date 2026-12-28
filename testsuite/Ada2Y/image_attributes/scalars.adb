--  Wide images and values of scalar types; images of access values

with Ada.Characters.Conversions; use Ada.Characters.Conversions;
with Ada.Text_IO; use Ada.Text_IO;
procedure Scalars is
   procedure Put_Line (Item : Wide_String) is
   begin
      Put_Line (To_String (Item));
   end Put_Line;

   procedure Put_Line (Item : Wide_Wide_String) is
   begin
      Put_Line (To_String (Item));
   end Put_Line;

   type Color is (Red, 'x', Dark_Green);
   type Percent is new Integer range 0 .. 100;
   type Byte is mod 256;
   type Money is delta 0.01 digits 8;
   type Real is digits 6;

   X : Integer := 345;
   C : Color := Dark_Green;
   P : Percent := 7;
   R : constant Real := -2.5;
   M : constant Money := 12.30;

   function Next (Y : Integer) return Integer is (Y + 1);
   function Next (Y : Percent) return Percent is (Y + 1);

   function Narrow (X : Color) return String renames Color'Image;
   function Wide (X : Integer) return Wide_String renames Integer'Wide_Image;

   generic
      type T is private;
      with function Image (X : T) return Wide_Wide_String;
   procedure Show (X : T);
   procedure Show (X : T) is
   begin
      Put_Line (Image (X));
   end Show;
   procedure Show_Color is new Show (Color, Color'Wide_Wide_Image);
   procedure Show_Real is new Show (Real, Real'Wide_Wide_Image);

   type Holder is record
      Target : access Integer;
   end record;
   H : Holder;

   type Link is access Integer;
   type Action is access procedure;
   L, M2 : Link;
   A : Action;
   N : access Integer;
begin
   Put_Line (X'Wide_Image & Integer'Wide_Image (-1) & Wide (3));
   Put_Line (C'Wide_Wide_Image & Color'Wide_Wide_Image ('x'));
   Put_Line (P'Wide_Image & Percent'Base'Wide_Image (-3));
   Put_Line (Byte'Wide_Image (Byte'Last) & R'Wide_Image & M'Wide_Image);
   Put_Line (Narrow (Red));
   Show_Color (C);
   Show_Real (R);
   --  Prefixes that are calls and attributes
   Put_Line (Next (X)'Image & Next (P)'Image & Percent'(4)'Image);
   Put_Line (X'Image'Length'Image & Integer'Max (X, 400)'Image);
   Put_Line (Color'Pos (C)'Image & Color'First'Image & Boolean'(X > 3)'Image);
   --  Characters
   Put_Line (Character'('a')'Image & ASCII.LF'Image & Character'Val (173)'Image);
   Put_Line (Wide_Character'('a')'Image);
   Put_Line (Character'Value ("nul")'Image & Character'Value ("'z'")'Image
     & Character'Value ("nel")'Image & Character'Value ("soft_hyphen")'Image
     & Wide_Character'Val (127)'Image);
   --  Values and widths
   Put_Line (Integer'Wide_Value (" 34 ")'Image & Color'Wide_Value ("red")'Image
     & Color'Wide_Wide_Value (" dark_GREEN")'Image & Byte'Wide_Width'Image
     & Color'Wide_Wide_Width'Image);
   --  Access values
   Put_Line (L'Image & A'Image & N'Image & H.Target'Image);
   L := new Integer'(3);
   N := new Integer'(4);
   A := Scalars'Access;
   Put_Line (L'Image (1 .. 8) & Boolean'Image (L'Image = N'Image)
     & A'Image (1 .. 8) & L.all'Image);
   M2 := L;
   Put_Line (Boolean'Image (Link'Image (L) = M2'Image));
   Put_Line (Integer'Base'Last'Image & Natural'Base'First'Image);
end Scalars;
