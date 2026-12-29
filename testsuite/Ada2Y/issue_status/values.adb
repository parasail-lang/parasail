package body Values is
   procedure Add_Pair (T : in out Table; Key : String; Value : Integer) is
   begin
      T.Total := T.Total + Key'Length * 100 + Value;
   end Add_Pair;
   procedure Add_Value (T : in out Table; Value : Integer) is
   begin
      T.Total := T.Total + Value;
   end Add_Value;
end Values;
