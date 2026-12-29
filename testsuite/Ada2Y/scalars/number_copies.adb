with System;
with Ada.Numerics;
with Ada.Text_IO; use Ada.Text_IO;
procedure Number_Copies is
   --  Named numbers whose value is an expanded name
   package K is
      N : constant := 15;
      F : constant := 1.5;
   end K;
   U : constant := K.N;
   G : constant := K.F;
   D : constant := System.Max_Digits;
   P : constant := Ada.Numerics.Pi;
   M : constant := System.Max_Int;
   Q : constant := System.Tick;
   B : constant := System.Min_Int;
   type S is range 7 .. U;
   type R is digits D;
   type X is delta 0.5 range 0.0 .. G * 2.0;
   type Arr is array (1 .. U) of Integer;
begin
   Put_Line (S'Last'Image & Integer'Image (R'Digits) & Arr'Length'Image
     & Boolean'Image (P > 3.14 and M > 0 and B < 0 and Q > 0.0));
   case Integer'(3) is
      when U      => null;
      when others => Put_Line ("ok");
   end case;
end Number_Copies;
