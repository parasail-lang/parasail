package body Ada.Numerics.Discrete_Random is

   package Numbers renames Ada.Numerics.Random_Numbers;

   function Random (Gen : Generator) return Result_Subtype is
     (Random (Gen, Result_Subtype'First, Result_Subtype'Last));

   function Random
     (Gen   : Generator;
      First : Result_Subtype;
      Last  : Result_Subtype) return Result_Subtype
   is
      Next : Numbers.State_Type := Gen.Current.Value;
      Low  : constant Integer := Result_Subtype'Pos (First);
      Result : Integer;
   begin
      if First > Last then
         raise Constraint_Error;
      end if;
      Numbers.Next_Integer
        (Next, Low, Result_Subtype'Pos (Last), Result);
      Gen.Current.Value := Next;
      return Result_Subtype'Val (Result);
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

   procedure Put_Image
     (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      Arg    : in State) is
   begin
      Buffer.Put (Image (Arg));
   end Put_Image;

end Ada.Numerics.Discrete_Random;
