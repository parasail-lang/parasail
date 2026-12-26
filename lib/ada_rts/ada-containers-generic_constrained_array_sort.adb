procedure Ada.Containers.Generic_Constrained_Array_Sort
  (Container : in out Array_Type) is

   procedure Sift_Down (Root, Last : Positive);
   --  Move the element at Root down in the heap that ends at Last

   function Nth (N : Positive) return Index_Type is
     (Index_Type'Val (Index_Type'Pos (Container'First) + N - 1));

   procedure Swap (Left, Right : Positive) is
      Temp : constant Element_Type := Container (Nth (Left));
   begin
      Container (Nth (Left)) := Container (Nth (Right));
      Container (Nth (Right)) := Temp;
   end Swap;

   procedure Sift_Down (Root, Last : Positive) is
      Parent : Positive := Root;
      Child  : Positive;
   begin
      while 2 * Parent <= Last loop
         Child := 2 * Parent;
         --  Not "Child < Last", which would use the formal "<" if the
         --  elements are integers, because instances are expanded textually
         if Child /= Last
           and then Container (Nth (Child)) < Container (Nth (Child + 1))
         then
            Child := Child + 1;
         end if;
         exit when not (Container (Nth (Parent)) < Container (Nth (Child)));
         Swap (Parent, Child);
         Parent := Child;
      end loop;
   end Sift_Down;

   Count : constant Natural := Container'Length;
begin
   for I in reverse 1 .. Count / 2 loop
      Sift_Down (I, Count);
   end loop;
   for Last in reverse 2 .. Count loop
      Swap (1, Last);
      Sift_Down (1, Last - 1);
   end loop;
end Ada.Containers.Generic_Constrained_Array_Sort;
