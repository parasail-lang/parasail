with Ada.Finalization;
package Logs is
   type Noisy is new Ada.Finalization.Limited_Controlled with record
      Id : Integer := 0;
   end record;
   procedure Finalize (X : in out Noisy);

   protected type Cell is
      procedure Set (N : Integer);
      function Get return Integer;
   private
      Value : Integer := 0;
   end Cell;

   type Holder is limited record
      N : Noisy;
      C : Cell;
   end record;
   H : Holder;

   type Root is abstract tagged limited null record;
   function Read (R : in out Root) return Integer is abstract;
   type Child is new Root with record
      C : Cell;
   end record;
   function Read (R : in out Child) return Integer;
   R : Child;
end Logs;
