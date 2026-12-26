package body System is

   function "<" (Left, Right : Address) return Boolean is
     (Integer (Left) < Integer (Right));

   function "<=" (Left, Right : Address) return Boolean is
     (Integer (Left) <= Integer (Right));

   function ">" (Left, Right : Address) return Boolean is
     (Integer (Left) > Integer (Right));

   function ">=" (Left, Right : Address) return Boolean is
     (Integer (Left) >= Integer (Right));

end System;
