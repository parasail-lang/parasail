package body Ada.Numerics.Float_Random is

   package Numbers renames Ada.Numerics.Random_Numbers;

   function Random (Gen : Generator) return Uniformly_Distributed is
      Next : Numbers.State_Type := Gen.Current.Value;
      Result : Float;
   begin
      Numbers.Next_Float (Next, Result);
      Gen.Current.Value := Next;
      return Result;
   end Random;

   procedure Reset (Gen : in Generator; Initiator : in Integer) is
   begin
      Gen.Current.Value := Numbers.Initial_State (Initiator);
   end Reset;

   procedure Reset (Gen : in Generator) is
   begin
      Gen.Current.Value := Numbers.Time_Dependent_State;
   end Reset;

   procedure Save (Gen : in Generator; To_State : out State) is
   begin
      To_State := Gen.Current.all;
   end Save;

   procedure Reset (Gen : in Generator; From_State : in State) is
   begin
      Gen.Current.all := From_State;
   end Reset;

   function Image (Of_State : State) return String is
     (Numbers.State_Type'Image (Of_State.Value));

   function Value (Coded_State : String) return State is
     ((Value => Numbers.State_Type'Value (Coded_State)));

end Ada.Numerics.Float_Random;
