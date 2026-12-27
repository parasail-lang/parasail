procedure Syntax is
   type Pair is record A, B : Integer := 0; end record;
   type List is array (1 .. 3) of Integer;
   P : Pair;
   L : List := (1, 2, 3);
begin
   P := (P with delta A => 1);
   P := (P with delta 1, 2);                --  positional
   P := (P with delta null record);         --  null record
   P := (P with delta A => <>);             --  a box
   L := (L with delta 1 => 5, others => 0); --  others
   L := (for I in 1 | 3 => 5, others => 0); --  not yet supported
end Syntax;
