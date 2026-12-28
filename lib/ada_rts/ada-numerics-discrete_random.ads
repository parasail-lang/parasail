--  Ada.Numerics.Discrete_Random (RM A.5.2)

private with Ada.Numerics.Random_Numbers;
private with Ada.Strings.Text_Buffers;

generic
   type Result_Subtype is (<>);
package Ada.Numerics.Discrete_Random
  with Global => in out synchronized
is

   --  Basic facilities.

   type Generator is limited private;

   function Random (Gen : Generator) return Result_Subtype
     with Global => overriding in out Gen;

   function Random
     (Gen   : Generator;
      First : Result_Subtype;
      Last  : Result_Subtype) return Result_Subtype
     with Global => overriding in out Gen;

   procedure Reset (Gen : in Generator; Initiator : in Integer)
     with Global => overriding in out Gen;
   procedure Reset (Gen : in Generator)
     with Global => overriding in out Gen;

   --  Advanced facilities.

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

end Ada.Numerics.Discrete_Random;
