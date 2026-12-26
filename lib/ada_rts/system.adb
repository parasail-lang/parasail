package body System is

   function "<" (Left, Right : Address) return Boolean is
     (Left.Value < Right.Value);

   function "<=" (Left, Right : Address) return Boolean is
     (Left.Value <= Right.Value);

   function ">" (Left, Right : Address) return Boolean is
     (Left.Value > Right.Value);

   function ">=" (Left, Right : Address) return Boolean is
     (Left.Value >= Right.Value);

end System;
