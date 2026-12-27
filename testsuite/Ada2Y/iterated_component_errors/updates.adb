procedure Updates is
   type Vec is array (Integer range <>) of Integer;
   function Change (X : in out Integer) return Integer is (X);
   V : constant Vec := (for I in 1 .. 4 => Change (I));  --  I is a constant
begin
   null;
end Updates;
