--  A formal type without a default needs an actual type
procedure Missing is
   generic
      type T1 is private or use Integer;
      type T2 is private;                                --  no default
   package G is
   end G;
   package I1 is new G (T2 => Integer);                  --  OK
   package I2 is new G;                                  --  ERROR:

   --  Types that depend on the missing one are not reported as well
   type Int_Ptr is access Integer;
   type Ints is array (Positive range <>) of Integer;
   generic
      type Element is private;
      type Ptr is access Element;
      type List is array (Positive range <>) of Element;
   package H is
   end H;
   package I3 is new H (Ptr => Int_Ptr, List => Ints);   --  ERROR:
   package I4 is new H (Integer, Int_Ptr, Ints);         --  OK
begin
   null;
end Missing;
