with Ada.Finalization;

package Wide_Items is

   --  An interface, and types that have it as a progenitor

   type Shape is limited interface;
   function Id (S : Shape) return Natural is abstract;

   type Item is new Ada.Finalization.Limited_Controlled and Shape with record
      N : Natural := 0;
   end record;
   overriding function Id (S : Item) return Natural is (S.N);
   overriding procedure Finalize (X : in out Item);

   type Plain is abstract tagged limited null record;
   type Holder is new Plain and Shape with record
      First, Second : Item;
   end record;
   overriding function Id (S : Holder) return Natural is (S.First.N);

   type Copied is new Ada.Finalization.Controlled with record
      N : Natural := 0;
   end record;
   overriding procedure Adjust (X : in out Copied);
   overriding procedure Finalize (X : in out Copied);

   Failure : exception;

   package Makers is
      function Extended (N : Natural) return Shape'Class;
      function Aggregate (N : Natural) return Shape'Class;
      function Holding (N : Natural) return Shape'Class;
      function Wide (N : Natural) return Plain'Class;
      function Early (N : Natural) return Item'Class;
      --  Leaves the extended return by "return;" if N is odd
      function Failing (N : Natural) return Item'Class;
      function Handled (N : Natural) return Item'Class;
      --  Raises and handles an exception in the extended return
      function Nested (N : Natural) return Item'Class;
      function In_Loop (N : Natural) return Item'Class;
      function Of_Copied (N : Natural) return Copied'Class;
      function Constant_Copied (X : Copied) return Copied'Class;
   end Makers;

end Wide_Items;
