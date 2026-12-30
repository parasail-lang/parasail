--  A value must be given; SPARK permits null, or no value
procedure Values is
   package P is
      type U is private with Default_Initial_Condition => null;   --  Error
   private
      type U is null record;
   end P;
begin
   null;
end Values;
