with Ada.Unchecked_Deallocation;

package body Ada.Containers.Ordered_Trees is

   procedure Free is new
     Ada.Unchecked_Deallocation (Key_Type, Key_Access);
   procedure Free is new
     Ada.Unchecked_Deallocation (Element_Type, Element_Access);
   procedure Free is new
     Ada.Unchecked_Deallocation (Node, Node_Access);
   procedure Deallocate is new
     Ada.Unchecked_Deallocation (Table, Table_Access);

   function Equivalent (Left, Right : Key_Type) return Boolean is
     (not (Left < Right) and then not (Right < Left));

   function Length (T : Table_Access) return Natural is
     (if T = null then 0 else T.Length);

   function Leftmost (N : Node_Access) return Node_Access is
      Result : Node_Access := N;
   begin
      while Result /= null and then Result.Left /= null loop
         Result := Result.Left;
      end loop;
      return Result;
   end Leftmost;

   function Rightmost (N : Node_Access) return Node_Access is
      Result : Node_Access := N;
   begin
      while Result /= null and then Result.Right /= null loop
         Result := Result.Right;
      end loop;
      return Result;
   end Rightmost;

   function First (T : Table_Access) return Node_Access is
     (if T = null then null else Leftmost (T.Root));

   function Last (T : Table_Access) return Node_Access is
     (if T = null then null else Rightmost (T.Root));

   function Next (N : Node_Access) return Node_Access is
      Child  : Node_Access := N;
      Result : Node_Access;
   begin
      if N.Right /= null then
         return Leftmost (N.Right);
      end if;
      Result := N.Parent;
      while Result /= null and then Result.Right = Child loop
         Child := Result;
         Result := Result.Parent;
      end loop;
      return Result;
   end Next;

   function Previous (N : Node_Access) return Node_Access is
      Child  : Node_Access := N;
      Result : Node_Access;
   begin
      if N.Left /= null then
         return Rightmost (N.Left);
      end if;
      Result := N.Parent;
      while Result /= null and then Result.Left = Child loop
         Child := Result;
         Result := Result.Parent;
      end loop;
      return Result;
   end Previous;

   function Floor (T : Table_Access; Key : Key_Type) return Node_Access is
      Next   : Node_Access;
      Result : Node_Access;
   begin
      if T /= null then
         Next := T.Root;
         while Next /= null loop
            if Key < Next.Key.all then
               Next := Next.Left;
            else
               Result := Next;
               Next := Next.Right;
            end if;
         end loop;
      end if;
      return Result;
   end Floor;

   function Ceiling (T : Table_Access; Key : Key_Type) return Node_Access is
      Next   : Node_Access;
      Result : Node_Access;
   begin
      if T /= null then
         Next := T.Root;
         while Next /= null loop
            if Next.Key.all < Key then
               Next := Next.Right;
            else
               Result := Next;
               Next := Next.Left;
            end if;
         end loop;
      end if;
      return Result;
   end Ceiling;

   function Find (T : Table_Access; Key : Key_Type) return Node_Access is
      Result : constant Node_Access := Ceiling (T, Key);
   begin
      if Result = null or else Key < Result.Key.all then
         return null;
      end if;
      return Result;
   end Find;

   procedure Rotate_Up (T : Table_Access; N : Node_Access) is
   --  Make the parent of N into a child of N
      Parent : constant Node_Access := N.Parent;
      Above  : constant Node_Access := Parent.Parent;
   begin
      if Parent.Left = N then
         Parent.Left := N.Right;
         if N.Right /= null then
            N.Right.Parent := Parent;
         end if;
         N.Right := Parent;
      else
         Parent.Right := N.Left;
         if N.Left /= null then
            N.Left.Parent := Parent;
         end if;
         N.Left := Parent;
      end if;
      Parent.Parent := N;
      N.Parent := Above;
      if Above = null then
         T.Root := N;
      elsif Above.Left = Parent then
         Above.Left := N;
      else
         Above.Right := N;
      end if;
   end Rotate_Up;

   procedure Link
     (T : Table_Access; Parent : Node_Access; Is_Left : Boolean;
      N : Node_Access) is
   --  Add N below Parent, which has no child there, or as the root
   begin
      N.Parent := Parent;
      if Parent = null then
         T.Root := N;
      elsif Is_Left then
         Parent.Left := N;
      else
         Parent.Right := N;
      end if;
      while N.Parent /= null and then N.Parent.Priority < N.Priority loop
         Rotate_Up (T, N);
      end loop;
   end Link;

   procedure Insert
     (T : in out Table_Access; Key : Key_Type;
      N : out Node_Access; Inserted : out Boolean)
   is
      Next    : Node_Access;
      Parent  : Node_Access;
      At_Most : Node_Access;  --  Last node with a key that is <= Key
      Is_Left : Boolean := False;
   begin
      if T = null then
         T := new Table;
      end if;
      Next := T.Root;
      while Next /= null loop
         Parent := Next;
         Is_Left := Key < Next.Key.all;
         if Is_Left then
            Next := Next.Left;
         else
            At_Most := Next;
            Next := Next.Right;
         end if;
      end loop;
      if At_Most /= null and then not (At_Most.Key.all < Key) then
         N := At_Most;
         Inserted := False;
         return;
      end if;

      T.Seed := (T.Seed * 16807) mod 2147483647;
      N := new Node;
      N.Key := new Key_Type'(Key);
      N.Priority := T.Seed;
      Link (T, Parent, Is_Left, N);
      T.Length := T.Length + 1;
      Inserted := True;
   end Insert;

   procedure Free_Node (N : Node_Access) is
      Old : Node_Access := N;
   begin
      Free (Old.Key);
      if Old.Element /= null then
         Free (Old.Element);
      end if;
      Free (Old);
   end Free_Node;

   procedure Unlink (T : Table_Access; N : Node_Access) is
   --  Remove N from the tree
   begin
      while N.Left /= null or else N.Right /= null loop
         if N.Left = null
           or else (N.Right /= null
                    and then N.Left.Priority < N.Right.Priority)
         then
            Rotate_Up (T, N.Right);
         else
            Rotate_Up (T, N.Left);
         end if;
      end loop;
      if N.Parent = null then
         T.Root := null;
      elsif N.Parent.Left = N then
         N.Parent.Left := null;
      else
         N.Parent.Right := null;
      end if;
   end Unlink;

   procedure Delete (T : Table_Access; N : Node_Access) is
   begin
      Unlink (T, N);
      T.Length := T.Length - 1;
      Free_Node (N);
   end Delete;

   procedure Replace_Key (T : Table_Access; N : Node_Access; Key : Key_Type) is
      Old     : Key_Access := N.Key;
      Copy    : constant Key_Access := new Key_Type'(Key);
      Next    : Node_Access;
      Parent  : Node_Access;
      Is_Left : Boolean := False;
   begin
      Unlink (T, N);
      N.Key := Copy;
      Next := T.Root;
      while Next /= null loop
         Parent := Next;
         Is_Left := Key < Next.Key.all;
         Next := (if Is_Left then Next.Left else Next.Right);
      end loop;
      Link (T, Parent, Is_Left, N);
      Free (Old);
   end Replace_Key;

   procedure Free_Subtree (N : Node_Access) is
   begin
      if N /= null then
         Free_Subtree (N.Left);
         Free_Subtree (N.Right);
         Free_Node (N);
      end if;
   end Free_Subtree;

   procedure Clear (T : Table_Access) is
      Old : Node_Access;
   begin
      if T /= null then
         Old := T.Root;
         T.Root := null;
         T.Length := 0;
         Free_Subtree (Old);
      end if;
   end Clear;

   procedure Free (T : in out Table_Access) is
   begin
      Check_Cursors (T);
      if T /= null then
         Clear (T);
         Deallocate (T);
      end if;
   end Free;

   function Copy_Subtree (N, Parent : Node_Access) return Node_Access is
      Result : Node_Access;
   begin
      if N /= null then
         Result := new Node;
         Result.Key := new Key_Type'(N.Key.all);
         if N.Element /= null then
            Result.Element := new Element_Type'(N.Element.all);
         end if;
         Result.Priority := N.Priority;
         Result.Parent := Parent;
         Result.Left := Copy_Subtree (N.Left, Result);
         Result.Right := Copy_Subtree (N.Right, Result);
      end if;
      return Result;
   end Copy_Subtree;

   function Copy (T : Table_Access) return Table_Access is
      Result : Table_Access;
   begin
      if Length (T) > 0 then
         Result := new Table;
         Result.Root := Copy_Subtree (T.Root, null);
         Result.Length := T.Length;
         Result.Seed := T.Seed;
      end if;
      return Result;
   end Copy;

   procedure Check_Cursors (T : Table_Access) is
   begin
      if T /= null then
         Tampering.Check_Cursors (T.Counts);
      end if;
   end Check_Cursors;

   procedure Check_Elements (T : Table_Access) is
   begin
      if T /= null then
         Tampering.Check_Elements (T.Counts);
      end if;
   end Check_Elements;

end Ada.Containers.Ordered_Trees;
