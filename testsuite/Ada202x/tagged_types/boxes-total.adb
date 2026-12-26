function Boxes.Total (Left, Right : Box'Class) return Integer is
begin
   return Left.Size + Right.Size;
end Boxes.Total;
