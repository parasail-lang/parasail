package Boxes is
   type Box is tagged private;
   function Make (Size : Integer) return Box;
   function Size (B : Box) return Integer;
private
   type Box is tagged record
      Its_Size : Integer := 0;
   end record;
end Boxes;
