with Ada.Unchecked_Deallocation;

package body Ada.Containers.Multiway_Trees is

   procedure Free is new
     Ada.Unchecked_Deallocation (Element_Type, Element_Access);
   procedure Free is new
     Ada.Unchecked_Deallocation (Tree_Data, Data_Access);

   ----------------------- Cursors -----------------------

   --  An assignment replaces the data of a tree, but a cursor to its root
   --  still designates the root afterward (RM A.18.10 (222/3) to (226/3) only
   --  concern elements).  The old root then refers to the tree.

   function Has_Moved (Position : Cursor) return Boolean is
     (Position.Ptr /= null and then Position.Ptr.Home /= null
      and then Position.Ptr.Home.Data /= null);

   function Node_Of (Position : Cursor) return Node_Access is
     (if Has_Moved (Position) then Position.Ptr.Home.Data.Root
      else Position.Ptr);

   function Data_Of (Position : Cursor) return Data_Access is
     (if Has_Moved (Position) then Position.Ptr.Home.Data else Position.Data);

   ----------------------- Checks -----------------------

   procedure Check_Node (Position : Cursor) is
   --  Check that Position designates a node, which might be the root
   begin
      if Position.Ptr = null then
         raise Constraint_Error with "Position cursor has no element";
      elsif Node_Of (Position).Is_Deleted then
         raise Program_Error with "Position cursor is invalid";
      end if;
   end Check_Node;

   procedure Check_Node (Container : Tree; Position : Cursor) is
   begin
      Check_Node (Position);
      if Data_Of (Position) /= Container.Data then
         raise Program_Error with
           "Position cursor denotes wrong container";
      end if;
   end Check_Node;

   procedure Check_Element (Position : Cursor) is
   --  Check that Position designates an element
   begin
      Check_Node (Position);
      if Position.Ptr.Parent = null then
         raise Program_Error with "Position cursor designates the root";
      end if;
   end Check_Element;

   procedure Check_Element (Container : Tree; Position : Cursor) is
   begin
      Check_Node (Container, Position);
      Check_Element (Position);
   end Check_Element;

   procedure Check_Place (Container : Tree; Parent, Before : Cursor) is
   --  Check that a child can be inserted there
   begin
      Check_Node (Container, Parent);
      if Before.Ptr /= null then
         Check_Node (Container, Before);
         if Before.Ptr.Parent /= Node_Of (Parent) then
            raise Constraint_Error with
              "Before cursor does not designate a child of Parent";
         end if;
      end if;
   end Check_Place;

   procedure Check_Room (Container : Tree; Count : Count_Type) is
   --  Raise an exception if Count elements cannot be added
   begin
      if Count >= Count_Type'Last - Container.Data.Count then
         raise Constraint_Error with "Too many elements";
      end if;
   end Check_Room;

   ----------------------- Tampering -----------------------

   function Is_Definite return Boolean is (Element_Type'Definite);

   function Tampering_With_Cursors_Prohibited
     (Container : Tree) return Boolean is
     (Container.Data /= null
      and then Tampering.Cursors_Prohibited (Container.Data.Counts));

   function Tampering_With_Elements_Prohibited
     (Container : Tree) return Boolean is
     (not Is_Definite and then Container.Data /= null
      and then Tampering.Elements_Prohibited (Container.Data.Counts));

   procedure Check_Cursors (Container : Tree) is
   begin
      if Container.Data /= null then
         Tampering.Check_Cursors (Container.Data.Counts);
      end if;
   end Check_Cursors;

   procedure Check_Elements (Container : Tree) is
   begin
      if Container.Data /= null and then not Is_Definite then
         Tampering.Check_Elements (Container.Data.Counts);
      end if;
   end Check_Elements;

   function Has_References (Container : Tree) return Boolean is
     (Tampering.Elements_Prohibited (Container.Data.Counts));
   --  Return True if there might be a reference to an element, so that the
   --  elements, which are then of a definite type, have to stay in place

   ----------------------- Nodes -----------------------

   function Cursor_To (Data : Data_Access; Item : Node_Access)
     return Cursor is
     (if Item = null then No_Element else (Data, Item));

   procedure Link (Parent, Before, Item : Node_Access) is
   --  Add Item to the children of Parent, in front of Before, or at the end
   --  if that is null
      After : Node_Access;
   begin
      if Before = null then
         After := Parent.Last;
         Parent.Last := Item;
      else
         After := Before.Prev;
         Before.Prev := Item;
      end if;
      Item.Parent := Parent;
      Item.Next := Before;
      Item.Prev := After;
      if After = null then
         Parent.First := Item;
      else
         After.Next := Item;
      end if;
   end Link;

   procedure Unlink (Item : Node_Access) is
   --  Remove Item from the children of its parent
   begin
      if Item.Prev = null then
         Item.Parent.First := Item.Next;
      else
         Item.Prev.Next := Item.Next;
      end if;
      if Item.Next = null then
         Item.Parent.Last := Item.Prev;
      else
         Item.Next.Prev := Item.Prev;
      end if;
   end Unlink;

   procedure Copy_Children
     (From, To : Node_Access; Count : in out Count_Type) is
   --  Add copies of the subtrees below From to the children of To, and add
   --  the number of them to Count
      Child : Node_Access := From.First;
      Item  : Node_Access;
   begin
      while Child /= null loop
         Item := new Node'
           (Item => new Element_Type'(Child.Item.all), others => <>);
         Link (To, null, Item);
         Count := Count + 1;
         Copy_Children (Child, Item, Count);
         Child := Child.Next;
      end loop;
   end Copy_Children;

   procedure Remove_Children (Item : Node_Access; Count : in out Count_Type) is
   --  Delete everything below Item, and subtract the number from Count
      Child : Node_Access := Item.First;
   begin
      while Child /= null loop
         Remove_Children (Child, Count);
         Free (Child.Item);
         Child.Is_Deleted := True;
         Count := Count - 1;
         Child := Child.Next;
      end loop;
      Item.First := null;
      Item.Last := null;
   end Remove_Children;

   function Size (Item : Node_Access) return Count_Type is
   --  Return the number of nodes in the subtree
      Child  : Node_Access := Item.First;
      Result : Count_Type := 1;
   begin
      while Child /= null loop
         Result := Result + Size (Child);
         Child := Child.Next;
      end loop;
      return Result;
   end Size;

   function Next_In (Top, Item : Node_Access) return Node_Access is
   --  Return the node after Item, in depth-first order, in the subtree of
   --  which Top is the root, or null if there is none
      Position : Node_Access := Item;
   begin
      if Position.First /= null then
         return Position.First;
      end if;
      while Position /= Top loop
         if Position.Next /= null then
            return Position.Next;
         end if;
         Position := Position.Parent;
      end loop;
      return null;
   end Next_In;

   function First_In (Top : Node_Access) return Node_Access is
   --  Return the first node of the subtree that has an element
     (if Top.Parent = null then Top.First else Top);

   function Is_Within (Item, Top : Node_Access) return Boolean is
   --  Return True if Top is Item or an ancestor of it
      Position : Node_Access := Item;
   begin
      while Position /= null loop
         if Position = Top then
            return True;
         end if;
         Position := Position.Parent;
      end loop;
      return False;
   end Is_Within;

   function Same_Children (Left, Right : Node_Access) return Boolean is
      L : Node_Access := Left.First;
      R : Node_Access := Right.First;
   begin
      while L /= null and then R /= null loop
         if not (L.Item.all = R.Item.all) or else not Same_Children (L, R) then
            return False;
         end if;
         L := L.Next;
         R := R.Next;
      end loop;
      return L = null and then R = null;
   end Same_Children;

   ----------------------- Trees -----------------------

   overriding procedure Initialize (Container : in out Tree) is
   begin
      Container.Data := new Tree_Data;
      Container.Data.Root := new Node;
   end Initialize;

   overriding procedure Adjust (Container : in out Tree) is
      Source : constant Data_Access := Container.Data;
   begin
      Initialize (Container);
      if Source /= null then
         Copy_Children
           (Source.Root, Container.Data.Root, Container.Data.Count);
      end if;
   end Adjust;

   overriding procedure Finalize (Container : in out Tree) is
   begin
      if Container.Data /= null then
         Clear (Container);
         Container.Data.Root.Is_Deleted := True;
         Container.Data.Root.Home := Container'Unchecked_Access;
         Free (Container.Data);
      end if;
   end Finalize;

   function Has_Element (Position : Cursor) return Boolean is
     (Position.Ptr /= null and then Position.Ptr.Parent /= null);

   function Equal_Subtree
     (Left_Position : Cursor; Right_Position : Cursor) return Boolean is
   begin
      Check_Node (Left_Position);
      Check_Node (Right_Position);
      if Is_Root (Left_Position) /= Is_Root (Right_Position) then
         return False;
      end if;
      return
        (Is_Root (Left_Position)
         or else Left_Position.Ptr.Item.all = Right_Position.Ptr.Item.all)
        and then Same_Children
          (Node_Of (Left_Position), Node_Of (Right_Position));
   end Equal_Subtree;

   overriding function "=" (Left, Right : Tree) return Boolean is
     (Left.Data.Count = Right.Data.Count
      and then Same_Children (Left.Data.Root, Right.Data.Root));

   function Empty_Tree return Tree is
      Result : Tree;
   begin
      return Result;
   end Empty_Tree;

   function Empty return Tree is
   begin
      return Result : Tree;
   end Empty;

   function Is_Empty (Container : Tree) return Boolean is
     (Container.Data.Count = 0);

   function Node_Count (Container : Tree) return Count_Type is
     (Container.Data.Count + 1);

   function Subtree_Node_Count (Position : Cursor) return Count_Type is
     (if Position.Ptr = null then 0 else Size (Node_Of (Position)));

   function Depth (Position : Cursor) return Count_Type is
      Item   : Node_Access := Node_Of (Position);
      Result : Count_Type := 0;
   begin
      while Item /= null loop
         Result := Result + 1;
         Item := Item.Parent;
      end loop;
      return Result;
   end Depth;

   function Is_Root (Position : Cursor) return Boolean is
     (Position.Ptr /= null and then Position.Ptr.Parent = null);

   function Is_Leaf (Position : Cursor) return Boolean is
     (Node_Of (Position) /= null and then Node_Of (Position).First = null);

   function Root (Container : Tree) return Cursor is
     ((Container.Data, Container.Data.Root));

   procedure Clear (Container : in out Tree) is
   begin
      Check_Cursors (Container);
      Remove_Children (Container.Data.Root, Container.Data.Count);
   end Clear;

   function Element (Position : Cursor) return Element_Type is
   begin
      Check_Element (Position);
      return Position.Ptr.Item.all;
   end Element;

   procedure Replace_Element
     (Container : in out Tree; Position : Cursor; New_Item : Element_Type) is
   begin
      Check_Elements (Container);
      Check_Element (Container, Position);
      if Has_References (Container) then
         Position.Ptr.Item.all := New_Item;
         return;
      end if;
      Free (Position.Ptr.Item);
      Position.Ptr.Item := new Element_Type'(New_Item);
   end Replace_Element;

   procedure Query_Element
     (Position : Cursor;
      Process : not null access procedure (Element : Element_Type)) is
      Mark : Tampering.Mark;
   begin
      Check_Element (Position);
      Mark.Start (Position.Data.Counts'Access, With_Elements => True);
      Process (Position.Ptr.Item.all);
   end Query_Element;

   procedure Update_Element
     (Container : in out Tree; Position : Cursor;
      Process : not null access procedure (Element : in out Element_Type)) is
      Mark : Tampering.Mark;
   begin
      Check_Element (Container, Position);
      Mark.Start (Container.Data.Counts'Access, With_Elements => True);
      Process (Position.Ptr.Item.all);
   end Update_Element;

   function Constant_Reference
     (Container : Tree; Position : Cursor) return Constant_Reference_Type is
   begin
      Check_Element (Container, Position);
      return Result : Constant_Reference_Type do
         Result.Element := Position.Ptr.Item;
         Result.Mark.Start (Container.Data.Counts'Access);
      end return;
   end Constant_Reference;

   function Reference
     (Container : in out Tree; Position : Cursor) return Reference_Type is
   begin
      Check_Element (Container, Position);
      return Result : Reference_Type do
         Result.Element := Position.Ptr.Item;
         Result.Mark.Start (Container.Data.Counts'Access);
      end return;
   end Reference;

   procedure Assign (Target : in out Tree; Source : Tree) is
   begin
      Check_Cursors (Target);
      if Target.Data /= Source.Data then
         Clear (Target);
         Copy_Children
           (Source.Data.Root, Target.Data.Root, Target.Data.Count);
      end if;
   end Assign;

   function Copy (Source : Tree) return Tree is (Source);

   procedure Move (Target : in out Tree; Source : in out Tree) is
   begin
      Check_Cursors (Target);
      Check_Cursors (Source);
      if Target.Data /= Source.Data then
         Clear (Target);
         Splice_Children
           (Target, Root (Target), No_Element, Source, Root (Source));
      end if;
   end Move;

   procedure Delete_Leaf
     (Container : in out Tree; Position : in out Cursor) is
   begin
      Check_Cursors (Container);
      Check_Element (Container, Position);
      if not Is_Leaf (Position) then
         raise Constraint_Error with
           "Position cursor does not designate a leaf";
      end if;
      Delete_Subtree (Container, Position);
   end Delete_Leaf;

   procedure Delete_Subtree
     (Container : in out Tree; Position : in out Cursor) is
   begin
      Check_Cursors (Container);
      Check_Element (Container, Position);
      Remove_Children (Position.Ptr, Container.Data.Count);
      Unlink (Position.Ptr);
      Free (Position.Ptr.Item);
      Position.Ptr.Is_Deleted := True;
      Container.Data.Count := Container.Data.Count - 1;
      Position := No_Element;
   end Delete_Subtree;

   procedure Swap (Container : in out Tree; I, J : Cursor) is
      Item : Element_Access;
   begin
      Check_Elements (Container);
      Check_Element (Container, I);
      Check_Element (Container, J);
      if Has_References (Container) then
         declare
            Copy : constant Element_Type := I.Ptr.Item.all;
         begin
            I.Ptr.Item.all := J.Ptr.Item.all;
            J.Ptr.Item.all := Copy;
         end;
         return;
      end if;
      Item := I.Ptr.Item;
      I.Ptr.Item := J.Ptr.Item;
      J.Ptr.Item := Item;
   end Swap;

   ----------------------- Searches -----------------------

   function Find_In_Subtree
     (Position : Cursor; Item : Element_Type) return Cursor
   is
      Next : Node_Access;
   begin
      Check_Node (Position);
      Next := First_In (Node_Of (Position));
      while Next /= null loop
         if Next.Item.all = Item then
            return (Data_Of (Position), Next);
         end if;
         Next := Next_In (Node_Of (Position), Next);
      end loop;
      return No_Element;
   end Find_In_Subtree;

   function Find (Container : Tree; Item : Element_Type) return Cursor is
     (Find_In_Subtree (Root (Container), Item));

   function Ancestor_Find
     (Position : Cursor; Item : Element_Type) return Cursor
   is
      Next : Node_Access := Node_Of (Position);
   begin
      Check_Node (Position);
      while Next.Parent /= null loop
         if Next.Item.all = Item then
            return (Data_Of (Position), Next);
         end if;
         Next := Next.Parent;
      end loop;
      return No_Element;
   end Ancestor_Find;

   function Contains (Container : Tree; Item : Element_Type) return Boolean is
     (Has_Element (Find (Container, Item)));

   ----------------------- Iteration -----------------------

   procedure Iterate
     (Container : Tree;
      Process : not null access procedure (Position : Cursor)) is
   begin
      Iterate_Subtree (Root (Container), Process);
   end Iterate;

   procedure Iterate_Subtree
     (Position : Cursor;
      Process : not null access procedure (Position : Cursor))
   is
      Next : Node_Access;
      Mark : Tampering.Mark;
   begin
      Check_Node (Position);
      Mark.Start (Data_Of (Position).Counts'Access);
      Next := First_In (Node_Of (Position));
      while Next /= null loop
         Process ((Data_Of (Position), Next));
         Next := Next_In (Node_Of (Position), Next);
      end loop;
   end Iterate_Subtree;

   function Iterate (Container : Tree)
     return Tree_Iterator_Interfaces.Parallel_Iterator'Class is
     (Iterate_Subtree (Root (Container)));

   function Iterate_Subtree (Position : Cursor)
     return Tree_Iterator_Interfaces.Parallel_Iterator'Class is
   begin
      Check_Node (Position);
      return Result : Subtree_Iterator do
         Result.Top := Position;
         Result.Mark.Start (Data_Of (Position).Counts'Access);
      end return;
   end Iterate_Subtree;

   overriding function First (Object : Subtree_Iterator) return Cursor is
     (Cursor_To (Data_Of (Object.Top), First_In (Node_Of (Object.Top))));

   overriding function Next
     (Object : Subtree_Iterator; Position : Cursor) return Cursor is
   begin
      if Position.Ptr = null then
         return No_Element;
      end if;
      Check_Node (Position);
      return Cursor_To
        (Data_Of (Position),
         Next_In (Node_Of (Object.Top), Node_Of (Position)));
   end Next;

   procedure Iterate_Children
     (Parent : Cursor;
      Process : not null access procedure (Position : Cursor))
   is
      Child : Node_Access;
      Mark : Tampering.Mark;
   begin
      Check_Node (Parent);
      Mark.Start (Data_Of (Parent).Counts'Access);
      Child := Node_Of (Parent).First;
      while Child /= null loop
         Process ((Data_Of (Parent), Child));
         Child := Child.Next;
      end loop;
   end Iterate_Children;

   procedure Reverse_Iterate_Children
     (Parent : Cursor;
      Process : not null access procedure (Position : Cursor))
   is
      Child : Node_Access;
      Mark : Tampering.Mark;
   begin
      Check_Node (Parent);
      Mark.Start (Data_Of (Parent).Counts'Access);
      Child := Node_Of (Parent).Last;
      while Child /= null loop
         Process ((Data_Of (Parent), Child));
         Child := Child.Prev;
      end loop;
   end Reverse_Iterate_Children;

   function Iterate_Children (Container : Tree; Parent : Cursor)
     return Tree_Iterator_Interfaces.Parallel_Reversible_Iterator'Class is
   begin
      Check_Node (Container, Parent);
      return Result : Child_Iterator do
         Result.Parent := Parent;
         Result.Mark.Start (Data_Of (Parent).Counts'Access);
      end return;
   end Iterate_Children;

   overriding function First (Object : Child_Iterator) return Cursor is
     (First_Child (Object.Parent));

   overriding function Last (Object : Child_Iterator) return Cursor is
     (Last_Child (Object.Parent));

   overriding function Next
     (Object : Child_Iterator; Position : Cursor) return Cursor is
     (Next_Sibling (Position));

   overriding function Previous
     (Object : Child_Iterator; Position : Cursor) return Cursor is
     (Previous_Sibling (Position));

   ----------------------- Children -----------------------

   function Child_Count (Parent : Cursor) return Count_Type is
      Child  : Node_Access;
      Result : Count_Type := 0;
   begin
      if Parent.Ptr /= null then
         Child := Node_Of (Parent).First;
      end if;
      while Child /= null loop
         Result := Result + 1;
         Child := Child.Next;
      end loop;
      return Result;
   end Child_Count;

   function Child_Depth (Parent, Child : Cursor) return Count_Type is
      Item   : Node_Access := Node_Of (Child);
      Result : Count_Type := 0;
   begin
      Check_Node (Parent);
      Check_Node (Child);
      while Item /= Node_Of (Parent) loop
         Result := Result + 1;
         Item := Item.Parent;
         if Item = null then
            raise Program_Error with "Parent is not an ancestor of Child";
         end if;
      end loop;
      return Result;
   end Child_Depth;

   procedure Insert_Child
     (Container : in out Tree; Parent : Cursor; Before : Cursor;
      New_Item : Element_Type; Count : Count_Type := 1)
   is
      Position : Cursor;
   begin
      Check_Cursors (Container);
      Insert_Child (Container, Parent, Before, New_Item, Position, Count);
   end Insert_Child;

   procedure Insert_Child
     (Container : in out Tree; Parent : Cursor; Before : Cursor;
      New_Item : Element_Type; Position : out Cursor;
      Count : Count_Type := 1)
   is
      Item, First : Node_Access;
   begin
      Check_Cursors (Container);
      Check_Place (Container, Parent, Before);
      if Count = 0 then
         Position := Before;
         return;
      end if;
      Check_Room (Container, Count);
      for I in 1 .. Count loop
         Item := new Node'
           (Item => new Element_Type'(New_Item), others => <>);
         Link (Node_Of (Parent), Before.Ptr, Item);
         if First = null then
            First := Item;
         end if;
      end loop;
      Container.Data.Count := Container.Data.Count + Count;
      Position := (Container.Data, First);
   end Insert_Child;

   procedure Insert_Child
     (Container : in out Tree; Parent : Cursor; Before : Cursor;
      Position : out Cursor; Count : Count_Type := 1)
   is
      Item, First : Node_Access;
   begin
      Check_Cursors (Container);
      Check_Place (Container, Parent, Before);
      if Count = 0 then
         Position := Before;
         return;
      end if;
      Check_Room (Container, Count);
      for I in 1 .. Count loop
         Item := new Node'(Item => new Element_Type, others => <>);
         Link (Node_Of (Parent), Before.Ptr, Item);
         if First = null then
            First := Item;
         end if;
      end loop;
      Container.Data.Count := Container.Data.Count + Count;
      Position := (Container.Data, First);
   end Insert_Child;

   procedure Prepend_Child
     (Container : in out Tree; Parent : Cursor; New_Item : Element_Type;
      Count : Count_Type := 1) is
   begin
      Check_Cursors (Container);
      Insert_Child
        (Container, Parent, First_Child (Parent), New_Item, Count);
   end Prepend_Child;

   procedure Append_Child
     (Container : in out Tree; Parent : Cursor; New_Item : Element_Type;
      Count : Count_Type := 1) is
   begin
      Check_Cursors (Container);
      Insert_Child (Container, Parent, No_Element, New_Item, Count);
   end Append_Child;

   procedure Delete_Children (Container : in out Tree; Parent : Cursor) is
   begin
      Check_Cursors (Container);
      Check_Node (Container, Parent);
      Remove_Children (Node_Of (Parent), Container.Data.Count);
   end Delete_Children;

   procedure Copy_Subtree
     (Target : in out Tree; Parent : Cursor; Before : Cursor;
      Source : Cursor)
   is
      Item : Node_Access;
   begin
      Check_Cursors (Target);
      Check_Place (Target, Parent, Before);
      if Source.Ptr = null then
         return;
      elsif Is_Root (Source) then
         raise Constraint_Error with "Source cursor designates the root";
      end if;
      Check_Room (Target, Size (Source.Ptr));
      --  The copy is complete before it is added, in case it is added to
      --  the subtree itself
      Item := new Node'
        (Item => new Element_Type'(Source.Ptr.Item.all), others => <>);
      Target.Data.Count := Target.Data.Count + 1;
      Copy_Children (Source.Ptr, Item, Target.Data.Count);
      Link (Node_Of (Parent), Before.Ptr, Item);
   end Copy_Subtree;

   procedure Splice_Subtree
     (Target : in out Tree; Parent : Cursor; Before : Cursor;
      Source : in out Tree; Position : in out Cursor)
   is
      Moved : Count_Type;
   begin
      Check_Cursors (Target);
      Check_Cursors (Source);
      if Target.Data = Source.Data then
         Splice_Subtree (Target, Parent, Before, Position);
         return;
      end if;
      Check_Place (Target, Parent, Before);
      Check_Element (Source, Position);
      Moved := Size (Position.Ptr);
      Check_Room (Target, Moved);
      Unlink (Position.Ptr);
      Link (Node_Of (Parent), Before.Ptr, Node_Of (Position));
      Source.Data.Count := Source.Data.Count - Moved;
      Target.Data.Count := Target.Data.Count + Moved;
      Position := (Target.Data, Position.Ptr);
   end Splice_Subtree;

   procedure Splice_Subtree
     (Container : in out Tree; Parent : Cursor; Before : Cursor;
      Position : Cursor) is
   begin
      Check_Cursors (Container);
      Check_Place (Container, Parent, Before);
      Check_Element (Container, Position);
      if Node_Of (Position).Parent = Node_Of (Parent)
        and then (Position.Ptr = Before.Ptr
                  or else Position.Ptr.Next = Before.Ptr)
      then
         return;
      elsif Is_Within (Node_Of (Parent), Node_Of (Position)) then
         raise Constraint_Error with "Position is an ancestor of Parent";
      end if;
      Unlink (Position.Ptr);
      Link (Node_Of (Parent), Before.Ptr, Node_Of (Position));
   end Splice_Subtree;

   procedure Move_Children (From, To, Before : Node_Access) is
      Child : Node_Access := From.First;
      Next  : Node_Access;
   begin
      while Child /= null loop
         Next := Child.Next;
         Unlink (Child);
         Link (To, Before, Child);
         Child := Next;
      end loop;
   end Move_Children;

   procedure Splice_Children
     (Target : in out Tree; Target_Parent : Cursor; Before : Cursor;
      Source : in out Tree; Source_Parent : Cursor)
   is
      Moved : Count_Type;
   begin
      Check_Cursors (Target);
      Check_Cursors (Source);
      if Target.Data = Source.Data then
         Splice_Children (Target, Target_Parent, Before, Source_Parent);
         return;
      end if;
      Check_Place (Target, Target_Parent, Before);
      Check_Node (Source, Source_Parent);
      Moved := Size (Node_Of (Source_Parent)) - 1;
      Check_Room (Target, Moved);
      Move_Children
        (Node_Of (Source_Parent), Node_Of (Target_Parent), Before.Ptr);
      Source.Data.Count := Source.Data.Count - Moved;
      Target.Data.Count := Target.Data.Count + Moved;
   end Splice_Children;

   procedure Splice_Children
     (Container : in out Tree; Target_Parent : Cursor; Before : Cursor;
      Source_Parent : Cursor) is
   begin
      Check_Cursors (Container);
      Check_Place (Container, Target_Parent, Before);
      Check_Node (Container, Source_Parent);
      if Node_Of (Target_Parent) = Node_Of (Source_Parent) then
         return;
      elsif Is_Within (Node_Of (Target_Parent), Node_Of (Source_Parent)) then
         raise Constraint_Error with
           "Source_Parent is an ancestor of Target_Parent";
      end if;
      Move_Children
        (Node_Of (Source_Parent), Node_Of (Target_Parent), Before.Ptr);
   end Splice_Children;

   function Parent (Position : Cursor) return Cursor is
     (if Position.Ptr = null then No_Element
      else Cursor_To (Position.Data, Position.Ptr.Parent));

   function First_Child (Parent : Cursor) return Cursor is
   begin
      Check_Node (Parent);
      return Cursor_To (Data_Of (Parent), Node_Of (Parent).First);
   end First_Child;

   function First_Child_Element (Parent : Cursor) return Element_Type is
     (Element (First_Child (Parent)));

   function Last_Child (Parent : Cursor) return Cursor is
   begin
      Check_Node (Parent);
      return Cursor_To (Data_Of (Parent), Node_Of (Parent).Last);
   end Last_Child;

   function Last_Child_Element (Parent : Cursor) return Element_Type is
     (Element (Last_Child (Parent)));

   function Next_Sibling (Position : Cursor) return Cursor is
     (if Position.Ptr = null then No_Element
      else Cursor_To (Position.Data, Position.Ptr.Next));

   function Previous_Sibling (Position : Cursor) return Cursor is
     (if Position.Ptr = null then No_Element
      else Cursor_To (Position.Data, Position.Ptr.Prev));

   procedure Next_Sibling (Position : in out Cursor) is
   begin
      Position := Next_Sibling (Position);
   end Next_Sibling;

   procedure Previous_Sibling (Position : in out Cursor) is
   begin
      Position := Previous_Sibling (Position);
   end Previous_Sibling;

   --  These have the tree as a parameter as well as a cursor

   function Has_Element (Container : Tree; Position : Cursor) return Boolean is
     (Position.Data = Container.Data and then Has_Element (Position));

   procedure Check_Meaningful (Container : Tree; Position : Cursor) is
   --  Check that Position is No_Element or designates a node of Container
   begin
      if Position /= No_Element then
         Check_Node (Container, Position);
      end if;
   end Check_Meaningful;

   function Is_Root (Container : Tree; Position : Cursor) return Boolean is
     (Data_Of (Position) = Container.Data and then Is_Root (Position));

   function Is_Ancestor_Of
     (Container : Tree; Parent : Cursor; Position : Cursor) return Boolean is
   begin
      Check_Meaningful (Container, Position);
      Check_Meaningful (Container, Parent);
      return Parent.Ptr /= null and then Position.Ptr /= null
        and then Is_Within (Node_Of (Position), Node_Of (Parent));
   end Is_Ancestor_Of;

   function Child_Depth
     (Container : Tree; Parent, Child : Cursor) return Count_Type is
   begin
      Check_Node (Container, Parent);
      Check_Node (Container, Child);
      return Child_Depth (Parent, Child);
   end Child_Depth;

   function Iterate_Subtree (Container : Tree; Position : Cursor)
     return Tree_Iterator_Interfaces.Parallel_Iterator'Class is
   begin
      Check_Node (Container, Position);
      return Iterate_Subtree (Position);
   end Iterate_Subtree;

   procedure Copy_Local_Subtree
     (Target : in out Tree; Parent : Cursor; Before : Cursor;
      Source : Cursor) is
   begin
      Check_Cursors (Target);
      Check_Place (Target, Parent, Before);
      Check_Meaningful (Target, Source);
      Copy_Subtree (Target, Parent, Before, Source);
   end Copy_Local_Subtree;

   procedure Copy_Subtree
     (Target : in out Tree; Parent : Cursor; Before : Cursor;
      Source : Tree; Subtree : Cursor) is
   begin
      Check_Cursors (Target);
      Check_Place (Target, Parent, Before);
      Check_Meaningful (Source, Subtree);
      Copy_Subtree (Target, Parent, Before, Subtree);
   end Copy_Subtree;

   function Subtree_Node_Count
     (Container : Tree; Position : Cursor) return Count_Type is
   begin
      Check_Meaningful (Container, Position);
      return Subtree_Node_Count (Position);
   end Subtree_Node_Count;

   function Depth
     (Container : Tree; Position : Cursor) return Count_Type is
   begin
      Check_Meaningful (Container, Position);
      return Depth (Position);
   end Depth;

   function Is_Leaf
     (Container : Tree; Position : Cursor) return Boolean is
   begin
      Check_Meaningful (Container, Position);
      return Is_Leaf (Position);
   end Is_Leaf;

   function Element
     (Container : Tree; Position : Cursor) return Element_Type is
   begin
      Check_Element (Container, Position);
      return Element (Position);
   end Element;

   function Child_Count
     (Container : Tree; Parent : Cursor) return Count_Type is
   begin
      Check_Meaningful (Container, Parent);
      return Child_Count (Parent);
   end Child_Count;

   function Parent
     (Container : Tree; Position : Cursor) return Cursor is
   begin
      Check_Meaningful (Container, Position);
      return Parent (Position);
   end Parent;

   function First_Child
     (Container : Tree; Parent : Cursor) return Cursor is
   begin
      Check_Node (Container, Parent);
      return First_Child (Parent);
   end First_Child;

   function First_Child_Element
     (Container : Tree; Parent : Cursor) return Element_Type is
   begin
      Check_Node (Container, Parent);
      return First_Child_Element (Parent);
   end First_Child_Element;

   function Last_Child
     (Container : Tree; Parent : Cursor) return Cursor is
   begin
      Check_Node (Container, Parent);
      return Last_Child (Parent);
   end Last_Child;

   function Last_Child_Element
     (Container : Tree; Parent : Cursor) return Element_Type is
   begin
      Check_Node (Container, Parent);
      return Last_Child_Element (Parent);
   end Last_Child_Element;

   function Next_Sibling
     (Container : Tree; Position : Cursor) return Cursor is
   begin
      Check_Meaningful (Container, Position);
      return Next_Sibling (Position);
   end Next_Sibling;

   function Previous_Sibling
     (Container : Tree; Position : Cursor) return Cursor is
   begin
      Check_Meaningful (Container, Position);
      return Previous_Sibling (Position);
   end Previous_Sibling;

   procedure Next_Sibling
     (Container : Tree; Position : in out Cursor) is
   begin
      Position := Next_Sibling (Container, Position);
   end Next_Sibling;

   procedure Previous_Sibling
     (Container : Tree; Position : in out Cursor) is
   begin
      Position := Previous_Sibling (Container, Position);
   end Previous_Sibling;

   procedure Query_Element
     (Container : Tree; Position : Cursor;
      Process : not null access procedure (Element : Element_Type)) is
   begin
      Check_Element (Container, Position);
      Query_Element (Position, Process);
   end Query_Element;

   function Find_In_Subtree
     (Container : Tree; Position : Cursor; Item : Element_Type)
      return Cursor is
   begin
      Check_Node (Container, Position);
      return Find_In_Subtree (Position, Item);
   end Find_In_Subtree;

   function Ancestor_Find
     (Container : Tree; Position : Cursor; Item : Element_Type)
      return Cursor is
   begin
      Check_Node (Container, Position);
      return Ancestor_Find (Position, Item);
   end Ancestor_Find;

   procedure Iterate_Subtree
     (Container : Tree; Position : Cursor;
      Process : not null access procedure (Position : Cursor)) is
   begin
      Check_Node (Container, Position);
      Iterate_Subtree (Position, Process);
   end Iterate_Subtree;

   procedure Iterate_Children
     (Container : Tree; Parent : Cursor;
      Process : not null access procedure (Position : Cursor)) is
   begin
      Check_Node (Container, Parent);
      Iterate_Children (Parent, Process);
   end Iterate_Children;

   procedure Reverse_Iterate_Children
     (Container : Tree; Parent : Cursor;
      Process : not null access procedure (Position : Cursor)) is
   begin
      Check_Node (Container, Parent);
      Reverse_Iterate_Children (Parent, Process);
   end Reverse_Iterate_Children;

   procedure Put_Image
     (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      Arg    : in Tree)
   is

      procedure Put_Children (Parent : Cursor; Is_First : Boolean) is
      --  A node with children is displayed as [element, child, ...]
         Child       : Cursor := First_Child (Parent);
         Needs_Comma : Boolean := not Is_First;
      begin
         while Has_Element (Child) loop
            if Needs_Comma then
               Buffer.Put (", ");
            end if;
            Needs_Comma := True;
            if Is_Leaf (Child) then
               Element_Type'Put_Image (Buffer, Element (Child));
            else
               Buffer.Put ("[");
               Element_Type'Put_Image (Buffer, Element (Child));
               Put_Children (Child, Is_First => False);
               Buffer.Put ("]");
            end if;
            Child := Next_Sibling (Child);
         end loop;
      end Put_Children;
   begin
      Buffer.Put ("[");
      Put_Children (Root (Arg), Is_First => True);
      Buffer.Put ("]");
   end Put_Image;

   -------------
   -- Streams --
   -------------

   --  Instances of the bounded and unbounded container use the same format,
   --  RM A.18.19 (12/3 .. 15/3)

   procedure Add_Children
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in out Tree; Parent : Cursor);
   --  Read the number of children of Parent, and the subtree of each child

   procedure Add_Children
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in out Tree; Parent : Cursor)
   is
      Num_Children : Count_Type;
   begin
      Count_Type'Read (Stream, Num_Children);
      for I in 1 .. Num_Children loop
         Append_Child (Item, Parent, Element_Type'Input (Stream));
         Add_Children (Stream, Item, Last_Child (Parent));
      end loop;
   end Add_Children;

   procedure Add_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in out Tree; Count : Count_Type)
   is
      pragma Unreferenced (Count);
   begin
      Add_Children (Stream, Item, Root (Item));
   end Add_Items;

   procedure Read_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Tree)
   is
      Count : Count_Type;
   begin
      Clear (Item);
      Count_Type'Read (Stream, Count);
      Add_Items (Stream, Item, Count);
   end Read_Items;

   procedure Write_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in Tree)
   is

      procedure Write_Children (Parent : Cursor) is
         Child : Cursor := First_Child (Parent);
      begin
         Count_Type'Write (Stream, Child_Count (Parent));
         while Has_Element (Child) loop
            Element_Type'Output (Stream, Element (Child));
            Write_Children (Child);
            Child := Next_Sibling (Child);
         end loop;
      end Write_Children;
   begin
      Count_Type'Write (Stream, Node_Count (Item) - 1);
      Write_Children (Root (Item));
   end Write_Items;

   procedure Read_Cursor
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Cursor)
   is
   begin
      raise Program_Error with "stream attribute of a cursor";
   end Read_Cursor;

   procedure Write_Cursor
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in Cursor)
   is
   begin
      raise Program_Error with "stream attribute of a cursor";
   end Write_Cursor;

   --  Written by build/make_stable_containers.py; do not edit.

   package body Stable is

      procedure Free is new
        Ada.Unchecked_Deallocation (Multiway_Trees.Tree, Owned_Access);

      overriding procedure Initialize (Container : in out Tree) is
      begin
         Container.Mark.Start
           (Container.Base.Data.Counts'Access, With_Elements => True);
      end Initialize;

      overriding procedure Finalize (Container : in out Tree) is
      begin
         Container.Mark.Stop;
         if Container.Owned /= null then
            Free (Container.Owned);
         end if;
      end Finalize;

      function Copy (Source : Multiway_Trees.Tree) return Tree is
         New_Base : constant Owned_Access :=
           new Multiway_Trees.Tree'(Source);
      begin
         return Result : Tree (New_Base) do
            Result.Owned := New_Base;
         end return;
      end Copy;

      function Empty_Tree return Tree is
        (Copy (Multiway_Trees.Empty_Tree));

      procedure Assign
        (Target : in out Multiway_Trees.Tree; Source : Tree) is
      begin
         Multiway_Trees.Assign (Target, Source.Base.all);
      end Assign;

      function No_Element return Cursor is
        (Outer => Multiway_Trees.No_Element);

      function Has_Element (Position : Cursor) return Boolean is
        (Multiway_Trees.Has_Element (Position.Outer));

      function Has_Element
        (Container : Tree; Position : Cursor) return Boolean is
        (Multiway_Trees.Has_Element (Container.Base.all, Position.Outer));

      function Constant_Reference
        (Container : Tree; Position : Cursor)
         return Constant_Reference_Type is
      begin
         Check_Element (Container.Base.all, Position.Outer);
         return (Element => Position.Outer.Ptr.Item);
      end Constant_Reference;

      function Reference
        (Container : in out Tree; Position : Cursor)
         return Reference_Type is
      begin
         Check_Element (Container.Base.all, Position.Outer);
         return (Element => Position.Outer.Ptr.Item);
      end Reference;

      type Iterator is limited new
        Tree_Iterator_Interfaces.Parallel_Iterator with
      record
         Inner : Multiway_Trees.Subtree_Iterator;
      end record;
      overriding function First (Object : Iterator) return Cursor is
        (Outer => First (Object.Inner));
      overriding function Next
        (Object : Iterator; Position : Cursor) return Cursor is
        (Outer => Next (Object.Inner, Position.Outer));
      overriding function Is_Split (Object : Iterator) return Boolean is
        (Is_Split (Object.Inner));
      overriding procedure Split_Into_Chunks
        (Object     : in out Iterator;
         Max_Chunks : in     Tree_Iterator_Interfaces.Chunk_Index);
      overriding function Chunk_Count
        (Object : Iterator) return Tree_Iterator_Interfaces.Chunk_Index is
        (Chunk_Count (Object.Inner));
      overriding function First
        (Object : Iterator;
         Chunk  : Tree_Iterator_Interfaces.Chunk_Index) return Cursor is
        (Outer => First (Object.Inner, Chunk));
      overriding function Next
        (Object   : Iterator;
         Position : Cursor;
         Chunk    : Tree_Iterator_Interfaces.Chunk_Index) return Cursor is
        (Outer => Next (Object.Inner, Position.Outer, Chunk));

      overriding procedure Split_Into_Chunks
        (Object     : in out Iterator;
         Max_Chunks : in     Tree_Iterator_Interfaces.Chunk_Index) is
      begin
         Split_Into_Chunks (Object.Inner, Max_Chunks);
      end Split_Into_Chunks;

      type Child_Iterator is limited new
        Tree_Iterator_Interfaces.Parallel_Reversible_Iterator with
      record
         Inner : Multiway_Trees.Child_Iterator;
      end record;
      overriding function First (Object : Child_Iterator) return Cursor is
        (Outer => First (Object.Inner));
      overriding function Next
        (Object : Child_Iterator; Position : Cursor) return Cursor is
        (Outer => Next (Object.Inner, Position.Outer));
      overriding function Last (Object : Child_Iterator) return Cursor is
        (Outer => Last (Object.Inner));
      overriding function Previous
        (Object : Child_Iterator; Position : Cursor) return Cursor is
        (Outer => Previous (Object.Inner, Position.Outer));
      overriding function Is_Split (Object : Child_Iterator) return Boolean is
        (Is_Split (Object.Inner));
      overriding procedure Split_Into_Chunks
        (Object     : in out Child_Iterator;
         Max_Chunks : in     Tree_Iterator_Interfaces.Chunk_Index);
      overriding function Chunk_Count
        (Object : Child_Iterator)
          return Tree_Iterator_Interfaces.Chunk_Index is
        (Chunk_Count (Object.Inner));
      overriding function First
        (Object : Child_Iterator;
         Chunk  : Tree_Iterator_Interfaces.Chunk_Index) return Cursor is
        (Outer => First (Object.Inner, Chunk));
      overriding function Next
        (Object   : Child_Iterator;
         Position : Cursor;
         Chunk    : Tree_Iterator_Interfaces.Chunk_Index) return Cursor is
        (Outer => Next (Object.Inner, Position.Outer, Chunk));

      overriding procedure Split_Into_Chunks
        (Object     : in out Child_Iterator;
         Max_Chunks : in     Tree_Iterator_Interfaces.Chunk_Index) is
      begin
         Split_Into_Chunks (Object.Inner, Max_Chunks);
      end Split_Into_Chunks;

      function "=" (Left, Right : Tree) return Boolean is
        (Multiway_Trees."=" (Left.Base.all, Right.Base.all));

      function Empty return Tree is
        (Copy (Multiway_Trees.Empty));

      function Is_Empty (Container : Tree) return Boolean is
        (Multiway_Trees.Is_Empty (Container.Base.all));

      function Node_Count (Container : Tree) return Count_Type is
        (Multiway_Trees.Node_Count (Container.Base.all));

      function Subtree_Node_Count
        (Container : Tree; Position : Cursor) return Count_Type is
        (Multiway_Trees.Subtree_Node_Count
          (Container.Base.all, Position.Outer));

      function Depth
        (Container : Tree; Position : Cursor) return Count_Type is
        (Multiway_Trees.Depth (Container.Base.all, Position.Outer));

      function Is_Root
        (Container : Tree; Position : Cursor) return Boolean is
        (Multiway_Trees.Is_Root (Container.Base.all, Position.Outer));

      function Is_Leaf
        (Container : Tree; Position : Cursor) return Boolean is
        (Multiway_Trees.Is_Leaf (Container.Base.all, Position.Outer));

      function Is_Ancestor_Of
        (Container : Tree; Parent : Cursor;
         Position : Cursor) return Boolean is
        (Multiway_Trees.Is_Ancestor_Of
           (Container.Base.all, Parent.Outer, Position.Outer));

      function Root (Container : Tree) return Cursor is
        (Outer => Multiway_Trees.Root (Container.Base.all));

      function Meaningful_For
        (Container : Tree; Position : Cursor) return Boolean is
        (Multiway_Trees.Meaningful_For (Container.Base.all, Position.Outer));

      function Element
        (Container : Tree; Position : Cursor) return Element_Type is
        (Multiway_Trees.Element (Container.Base.all, Position.Outer));

      procedure Replace_Element
        (Container : in out Tree; Position : Cursor;
         New_Item : Element_Type) is
      begin
         Multiway_Trees.Replace_Element
           (Container.Base.all, Position.Outer, New_Item);
      end Replace_Element;

      procedure Query_Element
        (Container : Tree; Position : Cursor;
         Process : not null access procedure (Element : Element_Type)) is
      begin
         Multiway_Trees.Query_Element
           (Container.Base.all, Position.Outer, Process);
      end Query_Element;

      procedure Update_Element
        (Container : in out Tree; Position : Cursor;
         Process : not null access procedure
           (Element : in out Element_Type)) is
      begin
         Multiway_Trees.Update_Element
           (Container.Base.all, Position.Outer, Process);
      end Update_Element;

      procedure Swap (Container : in out Tree; I, J : Cursor) is
      begin
         Multiway_Trees.Swap (Container.Base.all, I.Outer, J.Outer);
      end Swap;

      function Find (Container : Tree; Item : Element_Type) return Cursor is
        (Outer => Multiway_Trees.Find (Container.Base.all, Item));

      function Find_In_Subtree
        (Container : Tree; Position : Cursor; Item : Element_Type)
         return Cursor is
        (Outer => Multiway_Trees.Find_In_Subtree
           (Container.Base.all, Position.Outer, Item));

      function Ancestor_Find
        (Container : Tree; Position : Cursor; Item : Element_Type)
         return Cursor is
        (Outer => Multiway_Trees.Ancestor_Find
           (Container.Base.all, Position.Outer, Item));

      function Contains (Container : Tree;
      Item : Element_Type) return Boolean is
        (Multiway_Trees.Contains (Container.Base.all, Item));

      procedure Iterate
        (Container : Tree;
         Process : not null access procedure (Position : Cursor)) is

         procedure Visit (Position : Multiway_Trees.Cursor) is
         begin
            Process ((Outer => Position));
         end Visit;
      begin
         Multiway_Trees.Iterate (Container.Base.all, Visit'Access);
      end Iterate;

      procedure Iterate_Subtree
        (Container : Tree; Position : Cursor;
         Process : not null access procedure (Position : Cursor)) is

         procedure Visit (Position : Multiway_Trees.Cursor) is
         begin
            Process ((Outer => Position));
         end Visit;
      begin
         Multiway_Trees.Iterate_Subtree
           (Container.Base.all, Position.Outer, Visit'Access);
      end Iterate_Subtree;

      function Iterate (Container : Tree)
        return Tree_Iterator_Interfaces.Parallel_Iterator'Class
      is
      begin
         return Result : Iterator do
            Result.Inner.Top := Root (Container.Base.all);
         end return;
      end Iterate;

      function Iterate_Subtree (Container : Tree; Position : Cursor)
        return Tree_Iterator_Interfaces.Parallel_Iterator'Class
      is
      begin
         Check_Node (Container.Base.all, Position.Outer);
         return Result : Iterator do
            Result.Inner.Top := Position.Outer;
         end return;
      end Iterate_Subtree;

      function Child_Count
        (Container : Tree; Parent : Cursor) return Count_Type is
        (Multiway_Trees.Child_Count (Container.Base.all, Parent.Outer));

      function Child_Depth
        (Container : Tree; Parent, Child : Cursor) return Count_Type is
        (Multiway_Trees.Child_Depth
           (Container.Base.all, Parent.Outer, Child.Outer));

      function Parent
        (Container : Tree; Position : Cursor) return Cursor is
        (Outer => Multiway_Trees.Parent (Container.Base.all, Position.Outer));

      function First_Child
        (Container : Tree; Parent : Cursor) return Cursor is
        (Outer => Multiway_Trees.First_Child
          (Container.Base.all, Parent.Outer));

      function First_Child_Element
        (Container : Tree; Parent : Cursor) return Element_Type is
        (Multiway_Trees.First_Child_Element
          (Container.Base.all, Parent.Outer));

      function Last_Child
        (Container : Tree; Parent : Cursor) return Cursor is
        (Outer => Multiway_Trees.Last_Child
          (Container.Base.all, Parent.Outer));

      function Last_Child_Element
        (Container : Tree; Parent : Cursor) return Element_Type is
        (Multiway_Trees.Last_Child_Element (Container.Base.all, Parent.Outer));

      function Next_Sibling
        (Container : Tree; Position : Cursor) return Cursor is
        (Outer => Multiway_Trees.Next_Sibling
           (Container.Base.all, Position.Outer));

      function Previous_Sibling
        (Container : Tree; Position : Cursor) return Cursor is
        (Outer => Multiway_Trees.Previous_Sibling
           (Container.Base.all, Position.Outer));

      procedure Next_Sibling
        (Container : Tree; Position : in out Cursor) is
      begin
         Multiway_Trees.Next_Sibling (Container.Base.all, Position.Outer);
      end Next_Sibling;

      procedure Previous_Sibling
        (Container : Tree; Position : in out Cursor) is
      begin
         Multiway_Trees.Previous_Sibling (Container.Base.all, Position.Outer);
      end Previous_Sibling;

      procedure Iterate_Children
        (Container : Tree; Parent : Cursor;
         Process : not null access procedure (Position : Cursor)) is

         procedure Visit (Position : Multiway_Trees.Cursor) is
         begin
            Process ((Outer => Position));
         end Visit;
      begin
         Multiway_Trees.Iterate_Children
           (Container.Base.all, Parent.Outer, Visit'Access);
      end Iterate_Children;

      procedure Reverse_Iterate_Children
        (Container : Tree; Parent : Cursor;
         Process : not null access procedure (Position : Cursor)) is

         procedure Visit (Position : Multiway_Trees.Cursor) is
         begin
            Process ((Outer => Position));
         end Visit;
      begin
         Multiway_Trees.Reverse_Iterate_Children
           (Container.Base.all, Parent.Outer, Visit'Access);
      end Reverse_Iterate_Children;

      function Iterate_Children (Container : Tree; Parent : Cursor)
        return Tree_Iterator_Interfaces.Parallel_Reversible_Iterator'Class
      is
      begin
         Check_Node (Container.Base.all, Parent.Outer);
         return Result : Child_Iterator do
            Result.Inner.Parent := Parent.Outer;
         end return;
      end Iterate_Children;

   end Stable;

   --  End of the text written by make_stable_containers.py

end Ada.Containers.Multiway_Trees;
