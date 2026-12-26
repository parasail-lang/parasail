procedure Ada.Containers.Generic_Sort (First, Last : Index_Type'Base) is

   Count : constant Integer :=
     Index_Type'Pos (Last) - Index_Type'Pos (First) + 1;

   function Nth (N : Positive) return Index_Type is
     (Index_Type'Val (Index_Type'Pos (First) + N - 1));

   procedure Sift_Down (Root, Last : Positive) is
      Parent : Positive := Root;
      Child  : Positive;
   begin
      while 2 * Parent <= Last loop
         Child := 2 * Parent;
         --  Not "Child < Last", which would use the formal "<" if the
         --  elements are integers, because instances are expanded textually
         if Child /= Last and then Before (Nth (Child), Nth (Child + 1)) then
            Child := Child + 1;
         end if;
         exit when not Before (Nth (Parent), Nth (Child));
         Swap (Nth (Parent), Nth (Child));
         Parent := Child;
      end loop;
   end Sift_Down;

begin
   for I in reverse 1 .. Count / 2 loop
      Sift_Down (I, Count);
   end loop;
   for Last in reverse 2 .. Count loop
      Swap (Nth (1), Nth (Last));
      Sift_Down (1, Last - 1);
   end loop;
end Ada.Containers.Generic_Sort;
