package body Boxes is
   function Make (Size : Integer) return Box is (Its_Size => Size);
   function Size (B : Box) return Integer is (B.Its_Size);
end Boxes;
