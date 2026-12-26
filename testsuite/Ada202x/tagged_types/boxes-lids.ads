package Boxes.Lids is
   type Lidded_Box is new Box with record
      Is_Open : Boolean := True;
   end record;
   overriding function Make (Size : Integer) return Lidded_Box;
   procedure Close (B : in out Lidded_Box);
end Boxes.Lids;
