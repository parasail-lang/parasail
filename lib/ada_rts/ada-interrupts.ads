--  Ada.Interrupts (RM C.3.2)
--
--  There are no interrupts, so this has just the types.

package Ada.Interrupts
  with Nonblocking, Global => in out synchronized
is

   type Interrupt_ID is range 0 .. 63;

   function Is_Reserved (Interrupt : Interrupt_ID) return Boolean is (True);

   function Is_Attached (Interrupt : Interrupt_ID) return Boolean is (False);

end Ada.Interrupts;
