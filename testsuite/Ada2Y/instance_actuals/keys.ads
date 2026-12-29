package Keys is
   type Key is new Integer;
   function "<" (L, R : Key) return Boolean is (Integer (L) > Integer (R));
end Keys;
