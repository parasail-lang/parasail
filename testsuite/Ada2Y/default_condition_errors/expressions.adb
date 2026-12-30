--  Which expressions are possible, RM 7.3.3 (3/5, 4/5)
procedure Expressions is
   package P is
      type T is private
        with Default_Initial_Condition => Count (T);              --  Error
      function Count (X : T) return Integer;
      type U is private
        with Default_Initial_Condition => Helpers.Is_Fine (U);    --  Error
      type V is tagged private
        with Default_Initial_Condition => Helpers.Is_Fine (V);    --  Error
      type W is private
        with Default_Initial_Condition => Helpers.Is_Fine (Same_W (W));  --  Fine
      subtype Same_W is W;
      package Helpers is
         function Is_Fine (X : U) return Boolean;
         function Is_Fine (X : V) return Boolean;
         function Is_Fine (X : W) return Boolean;
      end Helpers;
   private
      type T is null record;
      type U is null record;
      type V is tagged null record;
      type W is null record;
   end P;
begin
   null;
end Expressions;
