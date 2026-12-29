--  Formal objects as the bounds of subtypes and in other expressions, where
--  the actual parameters are literals and constants, also of other packages
with Ada.Text_IO; use Ada.Text_IO;
with Limits;
procedure Ranges is
   Space : constant Character := ' ';
   One : constant Integer := 1;
   subtype Graphic is Character range Space .. ASCII.Tilde;
   subtype Control is Character range ASCII.NUL .. ASCII.US;
   type Letter is ('A', B);

   generic
      type T is (<>);
      Name : String;
      F, L : T;
   procedure Show;

   procedure Show is
      subtype Up is T range F .. L;
      subtype Down is T range L .. F;
      Count : Natural := 0;
   begin
      for X in Up loop
         Count := Count + 1;
      end loop;
      Put_Line (Name & T'Pos (Up'First)'Image & T'Pos (Up'Last)'Image
        & T'Pos (Down'First)'Image & T'Pos (Down'Last)'Image & Count'Image
        & Boolean'Image (T'First = F) & Boolean'Image (L in Up)
        & Boolean'Image (T'Last in Down));
   end Show;

   procedure S1 is new Show (Graphic, "Graphic", Space, ASCII.Tilde);
   procedure S2 is new Show (Control, "Control", ASCII.NUL, ASCII.US);
   procedure S3 is new Show (Character, "Character", ASCII.DEL, ASCII.DEL);
   procedure S4 is new Show (Letter, "Letter", 'A', B);
   procedure S5 is new Show (Integer, "Integer", One, 9);
   procedure S6 is new Show (Limits.Level, "Level", Limits.Low, Limits.High);
   procedure S7 is new Show (Limits.Color, "Color", Limits.Best, Limits.Blue);

   generic
      type Real is digits <>;
      Limit : Real;
   procedure Show_Real;
   procedure Show_Real is
      subtype Part is Real range 0.0 .. Limit;
   begin
      Put_Line (Boolean'Image (Part'Last = Limit) & Integer (Part'Last * 2.0)'Image);
   end Show_Real;
   procedure R1 is new Show_Real (Float, Limits.Ratio);
begin
   S1;
   S2;
   S3;
   S4;
   S5;
   S6;
   S7;
   R1;
end Ranges;
