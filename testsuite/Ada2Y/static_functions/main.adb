--  Static expression functions (RM 6.8), and other static expressions in the
--  definitions of types
with Ada.Text_IO; use Ada.Text_IO;
procedure Main is
   function Double (X : Integer) return Integer is (X * 2)
     with Static;
   function Plus (X : Integer; Y : Integer := 3) return Integer is
     (if X > 2 then Double (X) + Y else 0)
     with Static;

   type Color is (Red, Green, Blue);
   function Next (C : Color) return Color is
     (if C = Color'Last then Color'First else Color'Succ (C))
     with Static;
   function Code (C : Color) return Integer is
     (case C is when Red => 10, when Green | Blue => Color'Pos (C))
     with Static => Double (1) = 2;
   function Half (X : Long_Float) return Long_Float is (X / 2.0)
     with Static;

   type Int_1 is range Plus (1) .. Plus (Y => 1, X => 3);
   type Int_2 is range 0 .. Code (Next (Blue));
   type Word is mod Double (64);
   type Flt is digits Double (3) range Half (-1.0) .. Half (3.0);
   type Fix is delta Half (0.5) range 0.0 .. 10.0 with Small => Half (0.5);

   Number : constant := Double (7);

   --  Without static functions
   type Int_3 is range 0 .. (if 2 > 1 then 5 else 1 / 0);
   type Int_4 is range 0 .. Color'Pos (Blue) + Integer'Max (3, 4);
   type Int_5 is range 0 .. Boolean'Pos (3 in 1 .. 4);
   type Int_6 is range 0 .. Word'Pos (not 1);

   subtype Few is Integer
     with Static_Predicate => Few in Double (1) .. Double (2) | 9;
   Hue : Color := Green;
begin
   Put_Line (Int_1'First'Image & Int_1'Last'Image & Int_2'Last'Image);
   Put_Line (Word'Last'Image & Flt'Digits'Image & Number'Image);
   Put_Line (Flt'Image (Flt'First) & Flt'Image (Flt'Last));
   Put_Line (Boolean'Image (Fix'Small = 0.25));
   Put_Line (Int_3'Last'Image & Int_4'Last'Image & Int_5'Last'Image
             & Int_6'Last'Image);
   for I in Few loop
      Put (I'Image);
   end loop;
   New_Line;
   case Hue is
      when Next (Blue) | Next (Green) => Put_Line ("no");
      when Next (Red) => Put_Line ("yes");
   end case;
end Main;
