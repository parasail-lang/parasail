package body Boxes.Lids is
   overriding function Make (Size : Integer) return Lidded_Box is
     (Its_Size => Size, Is_Open => True);
   procedure Close (B : in out Lidded_Box) is
   begin
      B.Is_Open := False;
      B.Its_Size := B.Its_Size + 1;
   end Close;
end Boxes.Lids;
