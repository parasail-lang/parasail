--  Not part of the RM: the generator that Ada.Numerics.Float_Random and
--  Ada.Numerics.Discrete_Random use.  It is the "minimal standard" linear
--  congruential generator, combined from two steps when more bits are needed.

package Ada.Numerics.Random_Numbers is

   Modulus : constant := 2 ** 31 - 1;

   type State_Type is range 1 .. Modulus - 1;

   function Initial_State (Initiator : Integer) return State_Type;

   function Time_Dependent_State return State_Type;

   procedure Next_Integer
     (State : in out State_Type; Low, High : Integer; Result : out Integer);
   --  Set Result to a value in the range Low .. High

   procedure Next_Float (State : in out State_Type; Result : out Float);
   --  Set Result to a value in the range 0.0 .. 1.0

end Ada.Numerics.Random_Numbers;
