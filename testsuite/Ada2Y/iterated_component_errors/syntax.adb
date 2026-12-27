procedure Syntax is
   type Vec is array (Integer range <>) of Integer;
   V : Vec (1 .. 4);
begin
   V := (for I in reverse 1 | 2 => I, others => 0);
   V := (for I in reverse others => I);
   V := (for I in others | 1 => I);
   V := (for I in 1 .. 4 use I => I);
end Syntax;
