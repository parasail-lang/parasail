procedure Reductions is
   --  Each line with a comment has an error
   type Row is array (Positive range <>) of Integer;
   subtype Small is Integer range 0 .. 10;
   A : constant Row (1 .. 4) := (1, 2, 3, 4);
   N : Integer := 3;

   function Digit (Left, Right : Integer) return Integer is
     (Left * 10 + Right) with Nonblocking;
   function Add_Small (Left : Integer; Right : Small) return Integer is
     (Left + Right) with Nonblocking;
   function Blocks (Left, Right : Integer) return Integer is (Left + Right);
   function Three (Left, Middle, Right : Integer) return Integer is
     (Left + Middle + Right);
   function To_Float (Left : Float; Right : Integer) return Float is
     (Left + Float (Right));
   procedure Look (Left, Right : in Integer) is null;
begin
   N := [for I in reverse 1 .. 4 => I]'Reduce (Digit, 0);   --  reverse
   N := [for I in 1 .. 4 use I => I]'Reduce (Digit, 0);     --  use
   N := [parallel (C in 1 .. 2) for I in 1 .. 4 => I]'Reduce ("+", 0);  --  C
   N := N'Reduce (Digit, 0);                                --  not an array
   N := N'Parallel_Reduce (Digit, 0);                       --  the same
   N := A'Reduce (Digit);                                   --  no value
   N := A'Reduce (Reducer => Digit, Initial => 0);          --  wrong name
   N := A'Reduce (Three, 0);                                --  three inputs
   N := A'Reduce (Look, 0);                                 --  no "in out"
   N := A'Reduce (N, 0);                                    --  an object
   N := A'Reduce (To_Float, 0);                             --  wrong type
   N := A'Reduce (Digit, 'x');                              --  wrong type
   N := A'Parallel_Reduce (Add_Small, 0);                   --  subtypes
   N := A'Parallel_Reduce (Blocks, 0);                      --  might block
   N := A'Reduce (Add_Small, 0);
   N := A'Parallel_Reduce (Digit, 0);
end Reductions;
