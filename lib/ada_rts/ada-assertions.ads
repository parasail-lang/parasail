--  Ada.Assertions (RM 11.4.2)

package Ada.Assertions is
   pragma Pure;

   Assertion_Error : exception renames A2X.Core.Exceptions.Assertion_Error;
   --  This is what a failure of an assertion pragma or aspect raises

   procedure Assert (Check : in Boolean);
   procedure Assert (Check : in Boolean; Message : in String);

end Ada.Assertions;
