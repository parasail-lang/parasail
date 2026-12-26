--  Ada.Containers.Multiway_Trees
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Indefinite_Multiway_Trees;
procedure Trees is
   package Name_Trees is
     new Ada.Containers.Indefinite_Multiway_Trees (String);
   use Name_Trees;
   use type Ada.Containers.Count_Type;

   procedure Show (T : Tree) is
      procedure Show_One (C : Cursor) is
      begin
         Put_Line ((1 .. 2 * Integer (Depth (C)) => ' ') & Element (C)
                   & Child_Count (C)'Image);
      end Show_One;
   begin
      T.Iterate (Show_One'Access);
      Put_Line ("Nodes:" & T.Node_Count'Image);
   end Show;

   Family, Other : Tree;
   Ann, Bob, Cat, C : Cursor;
begin
   Put_Line (Boolean'Image (Family.Is_Empty)
             & Boolean'Image (Is_Root (Family.Root))
             & Boolean'Image (Has_Element (Family.Root)));
   Family.Insert_Child (Family.Root, No_Element, "Ann", Ann);
   Family.Append_Child (Ann, "Dan");
   Family.Insert_Child (Ann, First_Child (Ann), "Bob", Bob);
   Family.Append_Child (Bob, "Eve");
   Family.Append_Child (Bob, "Fay");
   Family.Insert_Child (Family.Root, No_Element, "Cat", Cat);
   Show (Family);

   for Name of Family loop
      Put (Name & " ");
   end loop;
   New_Line;
   for D in Family.Iterate_Children (Bob) loop
      Put (Element (D) & " ");
   end loop;
   New_Line;

   C := Family.Find ("Fay");
   Put_Line (Element (Parent (C)) & Child_Depth (Family.Root, C)'Image
             & Boolean'Image (Ancestor_Find (C, "Ann") = Ann)
             & Boolean'Image (Family.Contains ("Joe")));

   Other := Family;
   Put_Line (Boolean'Image (Other = Family));
   Family.Splice_Subtree (Cat, No_Element, Bob);
   Put_Line (Boolean'Image (Other = Family));
   Show (Family);

   begin
      Family.Splice_Subtree (Bob, No_Element, Cat);
   exception
      when Constraint_Error => Put_Line ("Cat is above Bob");
   end;
   begin
      Family.Delete_Leaf (Cat);
   exception
      when Constraint_Error => Put_Line ("Cat is not a leaf");
   end;
   begin
      Put_Line (Element (Family.Root));
   exception
      when Program_Error => Put_Line ("The root has no element");
   end;

   Other.Copy_Subtree (Other.Root, First_Child (Other.Root), Cat);
   Family.Delete_Subtree (Cat);
   Show (Family);
   Show (Other);
   Other.Splice_Children (Other.Root, No_Element, Family, Family.Root);
   Put_Line (Family.Node_Count'Image & Other.Node_Count'Image);
   Other.Clear;
   Put_Line (Boolean'Image (Other.Is_Empty));
end Trees;
