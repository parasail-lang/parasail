function Ada.Unchecked_Conversion (S : Source) return Target is
   type Source_Access is access all Source;
   type Target_Access is access all Target;

   function Convert (Ptr : Source_Access) return Target_Access
     with Import, External_Name => "#same_word";

   Object : aliased Source := S;
begin
   --  This works if both types are represented by one word, or by objects
   --  with the same number of components
   return Convert (Object'Unchecked_Access).all;
end Ada.Unchecked_Conversion;
