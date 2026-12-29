package body Bad is
   Zero : Integer := 0;
   function Div (X : Integer) return Integer is (X / Zero);
   task body Fails is
      V : Integer := Div (5);
   begin
      null;
   end Fails;
end Bad;
