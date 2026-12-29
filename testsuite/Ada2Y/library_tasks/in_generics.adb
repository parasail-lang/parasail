with Ada.Text_IO; use Ada.Text_IO;
with Instances; use Instances;
procedure In_Generics is
   X : Integer;
begin
   By_Two.All_Of_Them.One.Total (X);
   Put_Line (X'Image);
   By_Two.All_Of_Them.Two.Total (X);
   Put_Line (X'Image);
   By_Ten.All_Of_Them.One.Total (X);
   Put_Line (X'Image);
   By_Two.Store.Get (X);
   Put_Line (X'Image);
   By_Ten.Store.Get (X);
   Put_Line (X'Image);
   select
      By_Ten.Store.Get (X);
      Put_Line ("wrong");
   or
      delay 0.05;
      Put_Line ("store is empty");
   end select;
   Put_Line (By_Ten.All_Of_Them.Name & "");
end In_Generics;
