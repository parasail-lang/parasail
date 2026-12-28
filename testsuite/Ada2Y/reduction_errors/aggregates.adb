procedure Aggregates is
   --  "parallel" is only for a value sequence
   type Row is array (1 .. 4) of Integer;
   A : Row;
begin
   A := (parallel for I in 1 .. 4 => I);
   A := [parallel for I in 1 .. 4 => I];
end Aggregates;
