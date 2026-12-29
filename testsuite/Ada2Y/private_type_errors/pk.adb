package body Pk is
   function Mk return I is (1);
   function Mk return F is (1.0);
   function Mk return E is (Red);
   function Mk return M is (1);
   function Mk return A is (others => True);
   function Mk return R is (X => 1);
   function Mk return Ptr is (null);
   function Mk return S is ("abc");
   function "*" (X, Y : I) return I is (X + Y);
   function Secret return Integer is (Hidden + 1);
   V : I := C + 1;
begin
   if V < C then V := -V; end if;
end Pk;
