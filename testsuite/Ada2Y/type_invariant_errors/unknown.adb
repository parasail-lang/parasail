procedure Unknown is
   package P is
      type A is private with Type_Invariant => Is_Nice (A);        --  Wrong
      type B is tagged private
        with Type_Invariant'Class => Is_Nice (B);                  --  Wrong
   private
      type A is new Integer;
      type B is tagged null record;
   end P;
begin
   null;
end Unknown;
