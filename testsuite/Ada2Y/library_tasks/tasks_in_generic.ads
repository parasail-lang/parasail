generic
   Step : Integer;
package Tasks_In_Generic is
   task type Stepper (Count : Integer) is
      entry Total (N : out Integer);
   end Stepper;
   protected Store is
      procedure Put (N : Integer);
      entry Get (N : out Integer);
   private
      Value : Integer := 0;
      Is_Full : Boolean := False;
   end Store;
   type Group is limited record
      Name : Character := 'g';
      One  : Stepper (2);
      Two  : Stepper (5);
   end record;
   All_Of_Them : Group;
end Tasks_In_Generic;
