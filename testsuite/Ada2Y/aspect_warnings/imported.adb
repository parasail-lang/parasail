procedure Imported is
   --  This cannot work, so it is an error
   function Absolute (N : Integer) return Integer
     with Import, Convention => C, External_Name => "abs";
   N : Integer;
begin
   N := Absolute (-3);
end Imported;
