--  A generic parallel map and reduce, using one task for each part of the
--  data.  Compare with examples/map_reduce_expr.psl.

with Ada.Text_IO; use Ada.Text_IO;
procedure Map_Reduce is

   generic
      type Input is private;
      type Output is private;
      type Inputs is array (Positive range <>) of Input;
      Identity : Output;
      with function Map (Item : Input) return Output;
      with function Reduce (Left, Right : Output) return Output;
   function Generic_Map_Reduce
     (Items : Inputs; Num_Tasks : Positive := 4) return Output;

   function Generic_Map_Reduce
     (Items : Inputs; Num_Tasks : Positive := 4) return Output
   is
      type Outputs is array (1 .. Num_Tasks) of Output;
      Partial : Outputs := (others => Identity);
      Result : Output := Identity;
   begin
      declare
         task type Worker is
            entry Start (Number : Positive);
         end Worker;

         task body Worker is
            Me : Positive;
         begin
            accept Start (Number : Positive) do
               Me := Number;
            end Start;
            for I in Items'First + (Me - 1) * Items'Length / Num_Tasks
                  .. Items'First + Me * Items'Length / Num_Tasks - 1
            loop
               Partial (Me) := Reduce (Partial (Me), Map (Items (I)));
            end loop;
         end Worker;

         Workers : array (1 .. Num_Tasks) of Worker;
      begin
         for I in Workers'Range loop
            Workers (I).Start (I);
         end loop;
      end;  --  Waits for the workers

      for P of Partial loop
         Result := Reduce (Result, P);
      end loop;
      return Result;
   end Generic_Map_Reduce;

   type Integers is array (Positive range <>) of Integer;

   function Square (X : Integer) return Integer is (X * X);

   function Sum_Of_Squares is new Generic_Map_Reduce
     (Integer, Integer, Integers, 0, Square, "+");

   function Num_Digits (X : Integer) return Natural is
     (if X < 10 then 1 else 1 + Num_Digits (X / 10));

   function Most_Digits is new Generic_Map_Reduce
     (Input => Integer, Output => Natural, Inputs => Integers,
      Identity => 0, Map => Num_Digits, Reduce => Integer'Max);

   Numbers : Integers (1 .. 100);
begin
   for I in Numbers'Range loop
      Numbers (I) := I;
   end loop;
   Put_Line ("Sum of squares:" & Sum_Of_Squares (Numbers)'Image);
   Put_Line ("The same, with 7 tasks:"
             & Integer'Image (Sum_Of_Squares (Numbers, 7)));
   Put_Line ("Most digits:" & Integer'Image (Most_Digits (Numbers)));
   Put_Line ("Nothing:" & Integer'Image (Sum_Of_Squares (Numbers (1 .. 0))));
end Map_Reduce;
