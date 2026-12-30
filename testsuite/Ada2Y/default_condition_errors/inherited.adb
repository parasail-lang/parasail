--  Inherited unknown discriminants, RM 7.3.3 (5/5)
procedure Inherited is
   package P is
      type T (<>) is tagged private;
      type U is new T with private
        with Default_Initial_Condition => True;                   --  Error
      type V (N : Integer) is new T with private
        with Default_Initial_Condition => N > 0;                  --  Fine
   private
      type T is tagged null record;
      type U is new T with null record;
      type V (N : Integer) is new T with null record;
   end P;
   package Q is
      type W is new P.U with private
        with Default_Initial_Condition => True;                   --  Error
      type X is new P.V with private
        with Default_Initial_Condition => True;                   --  Fine
   private
      type W is new P.U with null record;
      type X is new P.V with null record;
   end Q;
begin
   null;
end Inherited;
