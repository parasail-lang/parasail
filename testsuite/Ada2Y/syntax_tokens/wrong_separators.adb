procedure Wrong_Separators is
   procedure Swap (A : in out Integer, B : in out Integer) is
      T : constant Integer := A;
   begin
      A := B;
      B := T;
   end Swap;
   X : Integer := 1:
   Y; Z : Integer := 2;
begin
   Swap (X; Y);
   case X is
      when 1 = > Z := 1;
      when 2 = Z := 2;
      when 3, 4 => Z := 3;
      when others : Z := 0;
   end case;
end Wrong_Separators;
