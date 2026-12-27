with Ada.Text_IO; use Ada.Text_IO;
with Prices;      use Prices;
procedure Constants is
   Day : Integer := 3;
begin
   Stock := 99;
   Put_Line (First'Image & Next'Image);
   Put_Line (Integer'Image (All_Prices (Day)));
   Day := All_Prices'Length - 1;
   Put_Line (Integer'Image (All_Prices (Day)));
   Put_Line (Bounds.Low'Image & Bounds.High'Image);
   Put_Line (Title);
end Constants;
