procedure Rules is
   type Color is (Red, Green, Blue);
   type Vec is array (Integer range <>) of Integer;
   type Mat is array (Integer range <>, Integer range <>) of Integer;
   type Colors is array (Color) of Color;
   subtype None is Integer range 2 .. 1;
   T : constant Vec := (1, 2, 3, 4);
   V : Vec (1 .. 4);
   N : Integer := 1;
   M : Mat (1 .. 2, 1 .. 2);
   C : Colors;
begin
   V := (for I in 1 .. 4 => Color'Pos (I));            --  wrong type of I
   V := (for I in 1 .. 3 => I, 4 => I);                --  I is not visible
   V := (for I in 1 | N => I, for I in 2 .. 4 => I);   --  not static
   V := (1 .. N => 1, 3 .. 4 => 2);                    --  not static
   V := (for I in 1 .. 3 => I, for I in 3 .. 4 => I);  --  3 twice
   V := (1 | 2 | 1 => 0, others => 1);                 --  1 twice
   V := (for I in 1 | 2 | 4 | 5 => I);                 --  no 3
   C := (for K in Red | Blue => K);                    --  no Green
   V := (1 .. 4 => 0, None => 1);                      --  null range
   V := (for X of T => X, 4 => 1);                     --  mixed
   V := (for X of T => X, others => 0);                --  mixed
   M := (for X of T => (1, 2));                        --  two dimensions
   M := (1 .. 2 => (for X of T => X));                 --  two dimensions
   M := (for I in 1 .. 2 => (1 .. I => 0));            --  I in a choice
   V := [for I in 1 .. 4 when I > 0 => I];             --  a filter
   V := [for I in 1 .. 4 use I => I];                  --  "use"
   V := (for I in 1 | N => I, others => 0);            --  not static
end Rules;
