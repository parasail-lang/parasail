package body Shapes is
   function Area (S : Shape) return Integer is (S.Count);
   function Area (S : Square) return Integer is (S.Side ** 2 * S.Count);
   function Make (Side : Integer) return Square is
     (Shape with Side => Side);
   function "<" (L, R : Key) return Boolean is (Integer (L) < Integer (R));
   function Key_Of (S : Square) return Key is (Key (S.Side));
   function Show (K : Key; Offset : Integer := 1) return String is
     (Integer'Image (Integer (K) + Offset));
end Shapes;
