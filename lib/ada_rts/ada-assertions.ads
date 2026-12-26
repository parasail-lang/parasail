--  Ada.Assertions (RM 11.4.2)

package Ada.Assertions is
   pragma Pure;

   Assertion_Error : exception;

   procedure Assert (Check : in Boolean);
   procedure Assert (Check : in Boolean; Message : in String);

end Ada.Assertions;
