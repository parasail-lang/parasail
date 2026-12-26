with Ada.Text_IO; use Ada.Text_IO;
procedure Array_Pointers is
   type EA is access all Integer;
   type Arr is array (Positive range <>) of EA;
   type AA is access Arr;
   type D is record Items : AA; Size, Last : Natural := 0; end record;
   type DA is access D;
   X : DA := new D;
   procedure Grow (Size : Natural) is
      N : AA;
   begin
      N := new Arr'(1 .. Size => null);
      Put_Line ("allocated" & Size'Image);
      for I in 1 .. X.Last loop N (I) := X.Items (I); end loop;
      X.Items := N;
      X.Size := Size;
   end Grow;
begin
   for I in 1 .. 5 loop
      Grow (I);
      X.Last := X.Last + 1;
      X.Items (X.Last) := new Integer'(I);
      Put_Line (I'Image);
   end loop;
   Put_Line (X.Items (3).all'Image);
end Array_Pointers;
