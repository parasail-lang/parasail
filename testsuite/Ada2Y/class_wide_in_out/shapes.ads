with Ada.Finalization;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
package Shapes is
   type Shape is tagged record
      Id   : Integer := 0;
      Name : Unbounded_String;
   end record;
   procedure Set (S : in out Shape; To : Integer);
   procedure Swap (A, B : in out Shape);
   function Image (S : Shape) return String;

   type Circle is new Shape with record
      Radius : Integer := 1;
   end record;
   procedure Set (S : in out Circle; To : Integer);
   procedure Swap (A, B : in out Circle);
   function Image (S : Circle) return String;

   type Tracked is new Ada.Finalization.Controlled with record
      Id : Integer := 0;
   end record;
   overriding procedure Adjust (T : in out Tracked);
   overriding procedure Finalize (T : in out Tracked);

   type Empty is tagged null record;
   procedure Clear (E : in out Empty);

   type Sized (Last : Natural) is tagged record
      Text : String (1 .. Last) := (others => ' ');
   end record;
   procedure Fill (S : in out Sized; C : Character);
end Shapes;
