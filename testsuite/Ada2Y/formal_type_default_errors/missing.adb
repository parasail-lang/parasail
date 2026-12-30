--  A formal type without a default needs an actual type
procedure Missing is
   generic
      type T1 is private or use Integer;
      type T2 is private;                                --  no default
   package G is
   end G;
   package I1 is new G (T2 => Integer);                  --  OK
   package I2 is new G;                                  --  ERROR:
begin
   null;
end Missing;
