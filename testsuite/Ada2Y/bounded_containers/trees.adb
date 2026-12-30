--  Bounded multiway trees
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Bounded_Multiway_Trees;
procedure Trees is
   use Ada.Containers;
   package Trees is new Bounded_Multiway_Trees (Integer);
   use Trees;

   procedure Show (T : Tree) is
      procedure Visit (Position : Cursor) is
      begin
         Put ((if Is_Leaf (Position) then Element (Position)'Image
               else Element (Position)'Image & "("));
         Iterate_Children (Position, Visit'Access);
         if not Is_Leaf (Position) then
            Put (")");
         end if;
      end Visit;
   begin
      Iterate_Children (T.Root, Visit'Access);
      New_Line;
   end Show;

   T : Tree (Capacity => 7);
   C, D : Cursor;
begin
   T.Append_Child (T.Root, 1);
   T.Append_Child (T.Root, 5);
   C := First_Child (T.Root);
   T.Append_Child (C, 2);
   T.Append_Child (C, 3, Count => 2);
   T.Prepend_Child (Last_Child (T.Root), 4);
   Show (T);
   Put_Line (T.Node_Count'Image & Subtree_Node_Count (C)'Image
     & Child_Count (C)'Image & Depth (First_Child (C))'Image);
   T.Insert_Child (C, No_Element, 9);
   begin
      T.Append_Child (C, 10);
      Put_Line ("no exception");
   exception
      when Capacity_Error => Put_Line ("Capacity_Error");
   end;
   Show (T);

   D := First_Child (C);

   --  Search, references and iteration
   Put_Line (Element (T.Find (4))'Image
     & Boolean'Image (T.Find (77) = No_Element) & T.Contains (9)'Image);
   T (D) := 20;
   for E of T loop
      Put (E'Image);
   end loop;
   New_Line;
   for P in T.Iterate_Children (C) loop
      T (P) := T (P) + 1;
   end loop;
   for P in reverse T.Iterate_Children (C) loop
      Put (Integer'Image (T (P)));
   end loop;
   New_Line;

   --  Changes of the structure
   T.Delete_Leaf (D);
   T.Splice_Subtree (T.Root, No_Element, First_Child (C));
   Show (T);
   T.Delete_Subtree (C);
   Show (T);

   --  The root still denotes the root after an assignment
   declare
      Copy_1 : Tree := T;
      Copy_2 : Tree (20);
      R : constant Cursor := Copy_2.Root;
   begin
      Put_Line (Boolean'Image (Copy_1 = T));
      Copy_2.Assign (T);
      Copy_2.Append_Child (R, 30);
      Show (Copy_2);
      Copy_1.Clear;
      Put_Line (Copy_1.Is_Empty'Image & T.Is_Empty'Image);
      Copy_2.Copy_Subtree (Copy_2.Root, No_Element, First_Child (R));
      Show (Copy_2);
      Put_Line (Boolean'Image (Equal_Subtree
        (First_Child (Copy_2.Root), Last_Child (Copy_2.Root))));
   end;
end Trees;
