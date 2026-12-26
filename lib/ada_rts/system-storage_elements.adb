package body System.Storage_Elements is

   function "+" (Left : Address; Right : Storage_Offset) return Address is
     (Value => Left.Value + Integer (Right));

   function "+" (Left : Storage_Offset; Right : Address) return Address is
     (Value => Integer (Left) + Right.Value);

   function "-" (Left : Address; Right : Storage_Offset) return Address is
     (Value => Left.Value - Integer (Right));

   function "-" (Left, Right : Address) return Storage_Offset is
     (Storage_Offset (Left.Value - Right.Value));

   function "mod" (Left : Address; Right : Storage_Offset)
     return Storage_Offset is
     (Storage_Offset (Left.Value mod Integer (Right)));

   function To_Address (Value : Integer_Address) return Address is
     (Value => Integer (Value));

   function To_Integer (Value : Address) return Integer_Address is
     (Integer_Address (Value.Value));

end System.Storage_Elements;
