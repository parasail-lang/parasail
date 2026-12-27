--  The default value of a parameter is evaluated at the call
procedure Default_Values is
   package P is
      D : Integer := 3;
      procedure Q (A : Integer; X : Integer := D) with Global => null;
   end P;
   package body P is
      procedure Q (A : Integer; X : Integer := D) is null;
   end P;
   procedure R with Global => null;
   procedure R is
   begin
      P.Q (1);                                             --  ERROR
      P.Q (1, 2);
   end R;
begin
   R;
end Default_Values;
