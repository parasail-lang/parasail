--  Integer types: ranges, attributes, operators, and the ends of the range

with Ada.Text_IO; use Ada.Text_IO;
procedure Integers is
   type Small is range -10 .. 10;
   subtype Digit is Small range 0 .. 9;
   type Octet is mod 256;
   type Clock is mod 12;

   procedure Show (Name : String; Value : Integer) is
   begin
      Put_Line (Name & " =" & Value'Image);
   end Show;

   function Next (D : Digit) return Digit is (D + 1);
   function Up (B : Small'Base) return Small'Base is (B + 1);

   Count : Natural;
   Hour : Clock := 10;
begin
   Show ("Small'First", Integer (Small'First));
   Show ("Digit'Last", Integer (Digit'Last));
   Show ("Octet'Modulus", Octet'Modulus);
   Show ("Digit'Pos (7)", Digit'Pos (7));
   Show ("Small'Val (-3)", Integer (Small'Val (-3)));
   Show ("Small'Value", Integer (Small'Value (" -8 ")));
   Show ("Small'Succ (4)", Integer (Small'Succ (4)));
   Show ("Integer'Min", Integer'Min (3, -4));
   Show ("Digit'Width", Digit'Width);

   Show ("-7 / 2", (-7) / 2);
   Show ("-7 rem 2", (-7) rem 2);
   Show ("-7 mod 2", (-7) mod 2);
   Show ("7 mod -4", 7 mod (-4));
   Show ("2 ** 10", 2 ** 10);
   Show ("abs", abs (-5));
   Show ("16#FF#", 16#FF#);
   Show ("1_000", 1_000);
   Show ("2#1010#E2", 2#1010#E2);

   for I in 1 .. 5 loop
      Hour := Hour + 1;
      Put (Hour'Image);
   end loop;
   New_Line;
   Put_Line (Octet'Image (not 5) & Octet'Image (5 xor 7)
             & Octet'Image (12 and 10) & Octet'Image (12 or 3)
             & Octet'Image (-1));

   --  Loops that end at the end of the type
   Count := 0;
   for I in Integer'Last - 2 .. Integer'Last loop
      Count := Count + 1;
   end loop;
   for I in reverse Integer'First .. Integer'First + 3 loop
      Count := Count + 1;
   end loop;
   for H in Clock loop
      Count := Count + 1;
   end loop;
   for H in reverse Clock loop
      Count := Count + 1;
   end loop;
   for O in Octet range 250 .. 255 loop
      Count := Count + 1;
   end loop;
   for I in 3 .. 2 loop
      Count := Count + 100;
   end loop;
   Show ("Count", Count);

   Show ("Up (10)", Integer (Up (10)));
   begin
      Show ("Next (8)", Integer (Next (8)));
      Show ("Next (9)", Integer (Next (9)));
   exception
      when Constraint_Error => Put_Line ("Next (9) is out of range");
   end;
   begin
      Hour := Clock (Count);
      Put_Line ("not reached");
   exception
      when Constraint_Error => Put_Line ("not a Clock");
   end;
   Put_Line (Boolean'Image (Small'(3) in Digit)
             & Boolean'Image (Small'(-3) not in Digit)
             & Boolean'Image (Count in 1 | 3 | 30 .. 40));
end Integers;
