--  The components of the full type are not visible in the aspect of the
--  partial view; discriminants and inherited components are
procedure Components is
   package P is
      type T is private
        with Default_Initial_Condition => T.Count = 0;            --  Error
      type U (Size : Natural) is private
        with Default_Initial_Condition => U.Size > 0;             --  Fine
      type V is tagged private
        with Default_Initial_Condition => 0 = V.Count,            --  Error
             Type_Invariant'Class => V.Count = 0;                 --  Error
      type Root is tagged record
         Weight : Integer := 0;
      end record;
      type W is new Root with private
        with Default_Initial_Condition => W.Weight = W.Count;     --  Error
      type X is tagged private
        with Default_Initial_Condition => X.Is_Fine;              --  Fine
      function Is_Fine (Object : X) return Boolean is (True);
   private
      type T is record
         Count : Integer := 0;
      end record;
      type U (Size : Natural) is null record;
      type V is tagged record
         Count : Integer := 0;
      end record;
      type W is new Root with record
         Count : Integer := 0;
      end record;
      type X is tagged null record;
   end P;
begin
   null;
end Components;
