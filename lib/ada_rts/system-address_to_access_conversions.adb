package body System.Address_To_Access_Conversions is

   function To_Number (Value : Object_Pointer) return Integer
     with Import, External_Name => "#same_word";
   function From_Number (Value : Integer) return Object_Pointer
     with Import, External_Name => "#same_word";

   function To_Pointer (Value : Address) return Object_Pointer is
   begin
      if Value = Null_Address then
         return null;
      end if;
      return From_Number (Value.Value);
   end To_Pointer;

   function To_Address (Value : Object_Pointer) return Address is
   begin
      if Value = null then
         return Null_Address;
      end if;
      return (Value => To_Number (Value));
   end To_Address;

end System.Address_To_Access_Conversions;
