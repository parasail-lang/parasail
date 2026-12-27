procedure Uses is
   type Int is record
      X : Integer;
   end record with Integer_Literal => Make;
   function Make (S : String) return Int is ((X => S'Length));
   type Plain is record
      X : Integer;
   end record;
   N : constant Integer := 5;
   A : Int := 1.0;                     --  no Real_Literal
   B : Int := "1";                     --  no String_Literal
   C : Plain := 1;                     --  no literals
   D : Int := N;                       --  not a literal
   Yes : constant Boolean := N = 5;
   E : Int := (if Yes then 1 else 1.0);   --  no Real_Literal
begin
   null;
end Uses;
