procedure Wrong is
   Huge : constant := 1.0E400;               --  OK
   A : constant := 1.0 / 0.0;                --  Error
   B : constant Long_Float := Huge;          --  Error
   C : constant Long_Float := Huge * 2.0;    --  Error
   D : constant := 1 + 0.5;                  --  Error
begin
   null;
end Wrong;
