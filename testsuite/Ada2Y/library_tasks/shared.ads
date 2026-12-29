package Shared is
   protected Counter is
      procedure Add (N : Integer);
      function Value return Integer;
      entry Wait_For_Ten;
   private
      Total : Integer := 1;
   end Counter;

   protected type Gate (Initial : Boolean) is
      entry Pass;
      procedure Open;
      function Is_Open return Boolean;
   private
      Opened : Boolean := Initial;
   end Gate;

   First  : Gate (True);
   Second : Gate (False);

   type Gate_Pair is record
      Left  : Gate (False);
      Right : Gate (True);
   end record;
   Both : Gate_Pair;

   type Slot is limited record
      Lock : Gate (True);
      Num  : Integer := 7;
   end record;
   type Slots is array (1 .. 3) of Slot;
   All_Slots : Slots;
end Shared;
