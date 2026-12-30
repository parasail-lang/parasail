--  Defaults that cannot be the actual type
procedure Kinds is
   package Pkg is
      type Shown is interface;
      type Item is new Shown with null record;
      type Hidden is abstract tagged null record;
   end Pkg;
   use Pkg;
   generic
      type T1 is tagged private or use Hidden;           --  ERROR:
      type T2 is abstract tagged private or use Hidden;  --  OK
      type T3 is interface or use Item;                  --  ERROR:
      type T4 is interface or use Shown;                 --  OK
      type T5 is interface and Shown or use Shown;       --  OK
   package G is
   end G;
   package I is new G;
begin
   null;
end Kinds;
