--  Operations that Ada 2022 added, with a container and a cursor
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Bounded_Hashed_Maps;
with Ada.Containers.Bounded_Ordered_Maps;
with Ada.Containers.Bounded_Multiway_Trees;
procedure Container_And_Cursor is
   use Ada.Containers;

   function Hash (N : Integer) return Hash_Type is (Hash_Type (abs N mod 7));

   package H_Maps is new Bounded_Hashed_Maps
     (Integer, Integer, Hash, Equivalent_Keys => "=");
   package O_Maps is new Bounded_Ordered_Maps (Integer, Integer);
   package Trees is new Bounded_Multiway_Trees (Integer);
   use Trees;

   HM : H_Maps.Map (Capacity => 3, Modulus => 5);
   OM : O_Maps.Map (Capacity => 3);
   T : Tree (Capacity => 7);
   C, D : Cursor;
begin
   for I in 1 .. 3 loop
      HM.Insert (I, I * I);
      OM.Insert (4 - I, I * I);
   end loop;
   declare
      C : H_Maps.Cursor := HM.Find (2);
      D : O_Maps.Cursor := OM.First;
   begin
      Put_Line (H_Maps.Has_Element (HM, C)'Image
        & H_Maps.Key (HM, C)'Image & H_Maps.Element (HM, C)'Image);
      while O_Maps.Has_Element (OM, D) loop
         Put (O_Maps.Key (OM, D)'Image & O_Maps.Element (OM, D)'Image);
         D := O_Maps.Next (OM, D);
      end loop;
      D := O_Maps.Previous (OM, OM.Last);
      Put_Line (";" & O_Maps.Key (D)'Image);
   end;

   T.Append_Child (T.Root, 1);
   C := First_Child (T.Root);
   T.Append_Child (C, 2);
   T.Append_Child (C, 3);
   D := First_Child (T, C);
   Put_Line (Has_Element (T, D)'Image & Element (T, D)'Image
     & Element (T, Next_Sibling (T, D))'Image & Is_Leaf (T, D)'Image
     & Is_Root (T, T.Root)'Image & Element (T, Parent (T, D))'Image
     & Depth (T, D)'Image & Child_Count (T, C)'Image);
   Put_Line (Is_Ancestor_Of (T, C, D)'Image & Is_Ancestor_Of (T, D, C)'Image
     & Meaningful_For (T, T.Root)'Image & Meaningful_For (T, D)'Image);
end Container_And_Cursor;
