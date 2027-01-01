with Lp; use Lp.Inner;
separate (Subunits)
protected body Prot is
   procedure Show is
   begin
      Put_Line (Y'Image);
   end Show;
   function Get return Integer is
   begin
      return Y + 1;
   end Get;
end Prot;
