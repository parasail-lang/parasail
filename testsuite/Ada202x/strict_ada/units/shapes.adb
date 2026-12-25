package body Shapes is
   procedure Show (K : in Kind) is
   begin
      count := Count + 1;
      case K is
         when Circle => COMMENT ("circle");
         when others => Comment ("square");
      end case;
   end Show;
end Shapes;
