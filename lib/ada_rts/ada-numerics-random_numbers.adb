package body Ada.Numerics.Random_Numbers is

   function Now return Integer
     with Import, External_Name => "#task_clock";

   procedure Step (State : in out State_Type) is
   begin
      State := State_Type (Integer (State) * 48_271 mod Modulus);
   end Step;

   function Initial_State (Initiator : Integer) return State_Type is
      Result : State_Type :=
        State_Type (Initiator mod (Modulus - 1) + 1);
   begin
      --  Similar initiators should not give similar numbers
      for I in 1 .. 3 loop
         Step (Result);
      end loop;
      return Result;
   end Initial_State;

   function Time_Dependent_State return State_Type is
     (Initial_State (Now / 1_000));

   procedure Next_Integer
     (State : in out State_Type; Low, High : Integer; Result : out Integer)
   is
      Fraction : Float;
      Size : constant Float := Float (High) - Float (Low) + 1.0;
   begin
      if Size <= 1_000_000.0 then
         --  Use the high-order bits, which are the better ones
         Step (State);
         Result := Low
           + (Integer (State) - 1) * (High - Low + 1) / (Modulus - 1);
      else
         Next_Float (State, Fraction);
         Result := Integer'Min
           (High, Integer (Float'Floor (Float (Low) + Fraction * Size)));
      end if;
   end Next_Integer;

   procedure Next_Float (State : in out State_Type; Result : out Float) is
      First : Float;
   begin
      Step (State);
      First := Float (Integer (State) - 1);
      Step (State);
      Result := (First + Float (Integer (State) - 1) / Float (Modulus - 1))
        / Float (Modulus - 1);
   end Next_Float;

end Ada.Numerics.Random_Numbers;
