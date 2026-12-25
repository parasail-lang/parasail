package body Shapes.More is
   procedure Show_All is
   begin
      Show (CIRCLE);
      Show (Square);
      Comment ("twice" & Integer'Image (TWICE (21)));
   end Show_All;
end Shapes.More;
