--  Ada.Containers.Tampering
--
--  Not in the RM.  It counts what prohibits tampering with a container
--  (RM A.18.2 (90/5 .. 97.1/5)): iterators, references, and calls of a
--  procedure that is given to an operation of the container.  The counts
--  belong to the data of the container, so they do not move, and a mark can
--  outlive the container.

with Ada.Finalization;

package Ada.Containers.Tampering
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   type Counter is range -2**31 .. 2**31 - 1 with Atomic;
   --  Atomic, since several tasks may read the same container

   type Tamper_Counts is limited record
      Cursors  : aliased Counter := 0;
      --  The number of those that prohibit only tampering with cursors
      Elements : aliased Counter := 0;
      --  The number of those that prohibit tampering with elements, and so
      --  with cursors as well
   end record;
   type Counts_Access is access all Tamper_Counts;

   function Cursors_Prohibited (Counts : Tamper_Counts) return Boolean is
     (Counts.Cursors /= 0 or else Counts.Elements /= 0);
   function Elements_Prohibited (Counts : Tamper_Counts) return Boolean is
     (Counts.Elements /= 0);

   procedure Check_Cursors (Counts : Tamper_Counts);
   procedure Check_Elements (Counts : Tamper_Counts);
   --  Raise Program_Error if this kind of tampering is prohibited

   type Mark is new Ada.Finalization.Limited_Controlled with private;
   --  Prohibits tampering with one container from Start until it is finalized

   procedure Start
     (Object : in out Mark; Counts : Counts_Access;
      With_Elements : Boolean := False)
     with Pre => not Is_Started (Object);

   procedure Stop (Object : in out Mark);
   --  Permit tampering again before Object is finalized.  Has no effect if
   --  it is not started.

   function Is_Started (Object : Mark) return Boolean;

   type Reference_Mark is new Ada.Finalization.Controlled with private;
   --  Prohibits tampering with elements, for a reference to an element, which
   --  can be copied

   procedure Start
     (Object : in out Reference_Mark; Counts : Counts_Access);

private

   type Mark is new Ada.Finalization.Limited_Controlled with record
      Counts        : Counts_Access;
      With_Elements : Boolean := False;
   end record;

   overriding procedure Finalize (Object : in out Mark);

   function Is_Started (Object : Mark) return Boolean is
     (Object.Counts /= null);

   type Reference_Mark is new Ada.Finalization.Controlled with record
      Counts : Counts_Access;
   end record;

   overriding procedure Adjust (Object : in out Reference_Mark);
   overriding procedure Finalize (Object : in out Reference_Mark);

end Ada.Containers.Tampering;
