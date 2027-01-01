--  A literal fits the integer type as well as the one derived from it
procedure Derived is
   type T is new Integer;
   procedure P (X : T) is null;
   procedure P (X : Integer) is null;
   V : T := 1;
begin
   P (V);      --  OK
   P (T'(3));  --  OK
   P (3);      --  ERROR
end Derived;
