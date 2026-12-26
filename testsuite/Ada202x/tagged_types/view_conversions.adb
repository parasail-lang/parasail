with Ada.Text_IO; use Ada.Text_IO;
procedure View_Conversions is
   package P is
      type Base is tagged record X : Integer := 1; end record;
      procedure Show (B : Base);
      type Kid is new Base with record Y : Integer := 7; end record;
      procedure Show (B : Kid);
   end P;
   package body P is
      procedure Show (B : Base) is
      begin Put_Line ("base" & Integer'Image (B.X));
      end Show;
      procedure Show (B : Kid) is
      begin Base (B).Show;
         Put_Line ("kid" & Integer'Image (B.Y));
      end Show;
   end P;
   use P;
   K : Kid;
   procedure Q (B : Base'Class) is
   begin B.Show;
      Put_Line (Integer'Image (Kid (B).Y));
      Kid (B).Show;
      Kid'Class (B).Show;
   end Q;
begin
   Q (K); Base'Class (K).Show; Base (K).X := 5; K.Show;
end View_Conversions;
