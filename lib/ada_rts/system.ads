--  System (RM 13.7)
--
--  There are no machine addresses in this implementation, so Address is
--  just an integer.

package System is
   pragma Pure;

   type Name is (ParaSail_Virtual_Machine);
   System_Name : constant Name := ParaSail_Virtual_Machine;

   --  System-Dependent Named Numbers:

   Min_Int : constant := -(2 ** 63 - 1);
   Max_Int : constant := 2 ** 63 - 1;

   Max_Binary_Modulus    : constant := 2 ** 64;
   Max_Nonbinary_Modulus : constant := 2 ** 63 - 1;

   Max_Base_Digits : constant := 15;
   Max_Digits      : constant := 15;

   Max_Mantissa : constant := 63;
   Fine_Delta   : constant := 2.0 ** (-63);

   Tick : constant := 0.000_001;

   --  Storage-related Declarations:

   type Address is private;
   Null_Address : constant Address;

   Storage_Unit : constant := 8;
   Word_Size    : constant := 64;
   Memory_Size  : constant := 2 ** 48;

   function "<"  (Left, Right : Address) return Boolean;
   function "<=" (Left, Right : Address) return Boolean;
   function ">"  (Left, Right : Address) return Boolean;
   function ">=" (Left, Right : Address) return Boolean;

   --  Other System-Dependent Declarations:

   type Bit_Order is (High_Order_First, Low_Order_First);
   Default_Bit_Order : constant Bit_Order := Low_Order_First;

   --  Priority-related declarations (see D.1):

   subtype Any_Priority is Integer range 0 .. 31;
   subtype Priority is Any_Priority range 0 .. 30;
   subtype Interrupt_Priority is Any_Priority range 31 .. 31;

   Default_Priority : constant Priority := 15;

private

   --  A record, so that it has no arithmetic operators
   type Address is record
      Value : Integer := 0;
   end record;
   Null_Address : constant Address := (Value => 0);

end System;
