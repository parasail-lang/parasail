procedure Ada.Unchecked_Deallocation (X : in out Name) is
begin
   "free_object" (X);
   X := null;
end Ada.Unchecked_Deallocation;
