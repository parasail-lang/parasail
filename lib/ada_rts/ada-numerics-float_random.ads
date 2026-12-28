--  Ada.Numerics.Float_Random (RM A.5.2)

private with Ada.Numerics.Random_Numbers;
private with Ada.Strings.Text_Buffers;

package Ada.Numerics.Float_Random
  with Global => in out synchronized
is

   --  Basic facilities

   type Generator is limited private;

   subtype Uniformly_Distributed is Float range 0.0 .. 1.0;

   function Random (Gen : Generator) return Uniformly_Distributed
     with Global => overriding in out Gen;

   procedure Reset (Gen : in Generator; Initiator : in Integer)
     with Global => overriding in out Gen;
   procedure Reset (Gen : in Generator)
     with Global => overriding in out Gen;

   --  Advanced facilities

   type State is private;

   procedure Save (Gen : in Generator; To_State : out State);
   procedure Reset (Gen : in Generator; From_State : in State)
     with Global => overriding in out Gen;

   Max_Image_Width : constant := 20;

   function Image (Of_State : State) return String;
   function Value (Coded_State : String) return State;

private

   --  A record, so that State does not match a literal
   type State is record
      Value : Ada.Numerics.Random_Numbers.State_Type := 1;
   end record
     with Put_Image => Put_Image;
   procedure Put_Image
     (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      Arg    : in State);

   type State_Access is access State;

   --  An access value, so that a generator of mode in can be changed
   type Generator is limited record
      Current : State_Access := new State;
   end record;

end Ada.Numerics.Float_Random;
