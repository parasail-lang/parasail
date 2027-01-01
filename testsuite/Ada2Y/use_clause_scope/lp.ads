package Lp is
   X : Integer := 1;
   type T is new Integer;
   package Inner is
      Y : Integer := 3;
   end Inner;
end Lp;
