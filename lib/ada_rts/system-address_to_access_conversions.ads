--  System.Address_To_Access_Conversions (RM 13.7.2)

generic
   type Object (<>) is limited private;
package System.Address_To_Access_Conversions
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   type Object_Pointer is access all Object;

   function To_Pointer (Value : Address) return Object_Pointer;
   function To_Address (Value : Object_Pointer) return Address;

end System.Address_To_Access_Conversions;
