--  System, Ada.IO_Exceptions and Ada.Assertions

with Report;
use Report;
with System, Ada.IO_Exceptions;
with Ada.Assertions;
use Ada.Assertions;
procedure System_Etc is
   use type System.Address;
   X : System.Address := System.Null_Address;
   Mode_Error : exception renames Ada.IO_Exceptions.Mode_Error;
begin
   Comment (Integer'Image (System.Max_Int) &
     Integer'Image (System.Word_Size) &
       Boolean'Image (X = System.Null_Address) &
         System.Bit_Order'Image (System.Default_Bit_Order) &
           System.Priority'Image (System.Priority'Last));
   if System."<" (X, System.Null_Address) then
      Comment ("wrong");
   end if;
   begin
      raise Ada.IO_Exceptions.Mode_Error;
   exception
      when Mode_Error =>
         Comment ("mode");
   end;
   begin
      Assert (True);
      Assert (False, "hello");
   exception
      when Assertion_Error =>
         Comment ("assert");
   end;
end System_Etc;
