with Lp; use Lp;
separate (Subunits)
procedure R is
   procedure Nested is
   begin
      Put_Line (X'Image);
   end Nested;
begin
   Nested;
end R;
