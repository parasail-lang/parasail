with Ada.Unchecked_Deallocation;

package body Ada.Containers.Ordered_Sets is

   procedure Free is new Ada.Unchecked_Deallocation
     (Element_Type, Implementation.Key_Access);

   function To_Cursor
     (Data : Implementation.Table_Access; Node : Implementation.Node_Access)
      return Cursor is
     (if Node = null then No_Element else (Data, Node));

   procedure Check_Cursor (Position : Cursor) is
   begin
      if Position.Node = null then
         raise Constraint_Error with "Position cursor equals No_Element";
      end if;
   end Check_Cursor;

   procedure Check_Cursor (Container : Set; Position : Cursor) is
   begin
      Check_Cursor (Position);
      if Position.Data /= Container.Data then
         raise Program_Error with
           "Position cursor designates wrong set";
      end if;
   end Check_Cursor;

   function Find_Key
     (Container : Set; Key : Element_Type) return Implementation.Node_Access is
   --  Raise Constraint_Error if it is not there
      Result : constant Implementation.Node_Access :=
        Implementation.Find (Container.Data, Key);
   begin
      if Result = null then
         raise Constraint_Error with "element not in set";
      end if;
      return Result;
   end Find_Key;

   ---------------
   -- Tampering --
   ---------------

   function Tampering_With_Cursors_Prohibited
     (Container : Set) return Boolean is
     (Implementation.Cursors_Prohibited (Container.Data));

   procedure Check_Cursors (Container : Set) is
   begin
      Implementation.Check_Cursors (Container.Data);
   end Check_Cursors;

   type Constant_Access is access constant Set;
   type Variable_Access is access all Set;
   function To_Variable (Ptr : Constant_Access) return Variable_Access
     with Import, External_Name => "#same_word";

   function Data_Of (Container : Set) return Implementation.Table_Access is
   --  Return the data, for an iterator.  An empty container might not have it
   --  yet.
   begin
      if Container.Data = null then
         To_Variable (Container'Unchecked_Access).Data :=
           new Implementation.Table;
      end if;
      return Container.Data;
   end Data_Of;

   procedure Add_Node
     (Container : in out Set; Item : Element_Type;
      Node : out Implementation.Node_Access; Inserted : out Boolean) is
   --  Add a node, unless there is one with an equivalent element
   begin
      Implementation.Insert (Container.Data, Item, Node, Inserted);
   end Add_Node;

   ----------------
   -- Life cycle --
   ----------------

   procedure Adjust (Container : in out Set) is
   begin
      Container.Data := Implementation.Copy (Container.Data);
   end Adjust;

   procedure Finalize (Container : in out Set) is
   begin
      Implementation.Free (Container.Data);
   end Finalize;

   function Empty_Set return Set is
   begin
      return Result : Set;
   end Empty_Set;

   function Empty return Set is
   begin
      return Result : Set;
   end Empty;

   procedure Assign (Target : in out Set; Source : Set) is
   begin
      Check_Cursors (Target);
      if Target.Data /= Source.Data then
         Target := Source;
      end if;
   end Assign;

   function Copy (Source : Set) return Set is
   begin
      return Source;
   end Copy;

   procedure Move (Target : in out Set; Source : in out Set) is
   begin
      Check_Cursors (Target);
      Check_Cursors (Source);
      if Target.Data /= Source.Data then
         Implementation.Free (Target.Data);
         Target.Data := Source.Data;
         Source.Data := null;
      end if;
   end Move;

   function Length (Container : Set) return Count_Type is
     (Count_Type (Implementation.Length (Container.Data)));

   function Is_Empty (Container : Set) return Boolean is
     (Implementation.Length (Container.Data) = 0);

   procedure Clear (Container : in out Set) is
   begin
      Check_Cursors (Container);
      Implementation.Clear (Container.Data);
   end Clear;

   function Equivalent_Elements (Left, Right : Element_Type) return Boolean is
     (Implementation.Equivalent (Left, Right));

   function "=" (Left, Right : Set) return Boolean is
      Next, Other : Implementation.Node_Access;
   begin
      if Length (Left) /= Length (Right) then
         return False;
      end if;
      Next := Implementation.First (Left.Data);
      while Next /= null loop
         Other := Implementation.Find (Right.Data, Next.Key.all);
         if Other = null or else not (Next.Key.all = Other.Key.all) then
            return False;
         end if;
         Next := Implementation.Next (Next);
      end loop;
      return True;
   end "=";

   function Equivalent_Sets (Left, Right : Set) return Boolean is
     (Length (Left) = Length (Right) and then Is_Subset (Left, Right));

   function To_Set (New_Item : Element_Type) return Set is
   begin
      return Result : Set do
         Insert (Result, New_Item);
      end return;
   end To_Set;

   --------------
   -- Elements --
   --------------

   function Element (Position : Cursor) return Element_Type is
   begin
      Check_Cursor (Position);
      return Position.Node.Key.all;
   end Element;

   procedure Set_Element
     (Node : Implementation.Node_Access; New_Item : Element_Type) is
   --  New_Item is equivalent to the old element
      Old : Implementation.Key_Access := Node.Key;
   begin
      Node.Key := new Element_Type'(New_Item);
      Free (Old);
   end Set_Element;

   procedure Replace_Element
     (Container : in out Set; Position : Cursor; New_Item : Element_Type) is
   begin
      Check_Cursors (Container);
      Check_Cursor (Container, Position);
      if Implementation.Equivalent (Position.Node.Key.all, New_Item) then
         Set_Element (Position.Node, New_Item);
      elsif Contains (Container, New_Item) then
         raise Program_Error with "attempt to replace existing element";
      else
         Implementation.Replace_Key
           (Container.Data, Position.Node, New_Item);
      end if;
   end Replace_Element;

   procedure Query_Element
     (Position : Cursor;
      Process : not null access procedure (Element : Element_Type)) is
      Mark : Tampering.Mark;
   begin
      Check_Cursor (Position);
      Mark.Start (Position.Data.Counts'Access);
      Process (Position.Node.Key.all);
   end Query_Element;

   function Constant_Reference
     (Container : Set; Position : Cursor) return Constant_Reference_Type is
   begin
      Check_Cursor (Container, Position);
      return Result : Constant_Reference_Type do
         Result.Element := Position.Node.Key;
         Result.Mark.Start (Container.Data.Counts'Access);
      end return;
   end Constant_Reference;

   -------------------------
   -- Insertion, deletion --
   -------------------------

   procedure Insert
     (Container : in out Set; New_Item : Element_Type;
      Position : out Cursor; Inserted : out Boolean) is
      Node : Implementation.Node_Access;
   begin
      Check_Cursors (Container);
      Add_Node (Container, New_Item, Node, Inserted);
      Position := To_Cursor (Container.Data, Node);
   end Insert;

   procedure Insert (Container : in out Set; New_Item : Element_Type) is
      Position : Cursor;
      Inserted : Boolean;
   begin
      Check_Cursors (Container);
      Insert (Container, New_Item, Position, Inserted);
      if not Inserted then
         raise Constraint_Error with
           "attempt to insert element already in set";
      end if;
   end Insert;

   procedure Include (Container : in out Set; New_Item : Element_Type) is
      Position : Cursor;
      Inserted : Boolean;
   begin
      Check_Cursors (Container);
      Insert (Container, New_Item, Position, Inserted);
      if not Inserted then
         Set_Element (Position.Node, New_Item);
      end if;
   end Include;

   procedure Replace (Container : in out Set; New_Item : Element_Type) is
   begin
      Check_Cursors (Container);
      Set_Element (Find_Key (Container, New_Item), New_Item);
   end Replace;

   procedure Exclude (Container : in out Set; Item : Element_Type) is
      Node : constant Implementation.Node_Access :=
        Implementation.Find (Container.Data, Item);
   begin
      Check_Cursors (Container);
      if Node /= null then
         Implementation.Delete (Container.Data, Node);
      end if;
   end Exclude;

   procedure Delete (Container : in out Set; Item : Element_Type) is
   begin
      Check_Cursors (Container);
      Implementation.Delete (Container.Data, Find_Key (Container, Item));
   end Delete;

   procedure Delete (Container : in out Set; Position : in out Cursor) is
   begin
      Check_Cursors (Container);
      Check_Cursor (Container, Position);
      Implementation.Delete (Container.Data, Position.Node);
      Position := No_Element;
   end Delete;

   procedure Delete_First (Container : in out Set) is
   begin
      Check_Cursors (Container);
      if not Is_Empty (Container) then
         Implementation.Delete
           (Container.Data, Implementation.First (Container.Data));
      end if;
   end Delete_First;

   procedure Delete_Last (Container : in out Set) is
   begin
      Check_Cursors (Container);
      if not Is_Empty (Container) then
         Implementation.Delete
           (Container.Data, Implementation.Last (Container.Data));
      end if;
   end Delete_Last;

   function First_Element (Container : Set) return Element_Type is
     (Element (First (Container)));

   function Last_Element (Container : Set) return Element_Type is
     (Element (Last (Container)));

   function "<" (Left, Right : Cursor) return Boolean is
   begin
      Check_Cursor (Left);
      Check_Cursor (Right);
      return Left.Node.Key.all < Right.Node.Key.all;
   end "<";

   function ">" (Left, Right : Cursor) return Boolean is
     (Right < Left);

   --------------------
   -- Set operations --
   --------------------

   procedure Union (Target : in out Set; Source : Set) is
      Next     : Implementation.Node_Access;
      Position : Cursor;
      Inserted : Boolean;
   begin
      Check_Cursors (Target);
      if Target.Data /= Source.Data then
         Next := Implementation.First (Source.Data);
         while Next /= null loop
            Insert (Target, Next.Key.all, Position, Inserted);
            Next := Implementation.Next (Next);
         end loop;
      end if;
   end Union;

   procedure Keep
     (Target : in out Set; Source : Set; If_In_Source : Boolean) is
   --  Delete the elements of Target that are in Source, or those that are not
      Next : Implementation.Node_Access := Implementation.First (Target.Data);
      Node : Implementation.Node_Access;
   begin
      while Next /= null loop
         Node := Next;
         Next := Implementation.Next (Next);
         if Contains (Source, Node.Key.all) /= If_In_Source then
            Implementation.Delete (Target.Data, Node);
         end if;
      end loop;
   end Keep;

   procedure Intersection (Target : in out Set; Source : Set) is
   begin
      Check_Cursors (Target);
      if Target.Data /= Source.Data then
         Keep (Target, Source, If_In_Source => True);
      end if;
   end Intersection;

   procedure Difference (Target : in out Set; Source : Set) is
   begin
      Check_Cursors (Target);
      if Target.Data = Source.Data then
         Clear (Target);
      else
         Keep (Target, Source, If_In_Source => False);
      end if;
   end Difference;

   procedure Symmetric_Difference (Target : in out Set; Source : Set) is
      Next : Implementation.Node_Access;
   begin
      Check_Cursors (Target);
      if Target.Data = Source.Data then
         Clear (Target);
         return;
      end if;
      Next := Implementation.First (Source.Data);
      while Next /= null loop
         if Contains (Target, Next.Key.all) then
            Exclude (Target, Next.Key.all);
         else
            Insert (Target, Next.Key.all);
         end if;
         Next := Implementation.Next (Next);
      end loop;
   end Symmetric_Difference;

   function Union (Left, Right : Set) return Set is
   begin
      return Result : Set := Left do
         Union (Result, Right);
      end return;
   end Union;

   function Intersection (Left, Right : Set) return Set is
   begin
      return Result : Set := Left do
         Intersection (Result, Right);
      end return;
   end Intersection;

   function Difference (Left, Right : Set) return Set is
   begin
      return Result : Set := Left do
         Difference (Result, Right);
      end return;
   end Difference;

   function Symmetric_Difference (Left, Right : Set) return Set is
   begin
      return Result : Set := Left do
         Symmetric_Difference (Result, Right);
      end return;
   end Symmetric_Difference;

   function Overlap (Left, Right : Set) return Boolean is
      Next : Implementation.Node_Access := Implementation.First (Left.Data);
   begin
      while Next /= null loop
         if Contains (Right, Next.Key.all) then
            return True;
         end if;
         Next := Implementation.Next (Next);
      end loop;
      return False;
   end Overlap;

   function Is_Subset (Subset : Set; Of_Set : Set) return Boolean is
      Next : Implementation.Node_Access := Implementation.First (Subset.Data);
   begin
      while Next /= null loop
         if not Contains (Of_Set, Next.Key.all) then
            return False;
         end if;
         Next := Implementation.Next (Next);
      end loop;
      return True;
   end Is_Subset;

   function Has_Element (Position : Cursor) return Boolean is
     (Position.Node /= null);

   function First (Container : Set) return Cursor is
     (To_Cursor (Container.Data, Implementation.First (Container.Data)));

   function Next (Position : Cursor) return Cursor is
     (if Position.Node = null then No_Element
      else To_Cursor (Position.Data, Implementation.Next (Position.Node)));

   procedure Next (Position : in out Cursor) is
   begin
      Position := Next (Position);
   end Next;

   function Last (Container : Set) return Cursor is
     (To_Cursor (Container.Data, Implementation.Last (Container.Data)));

   function Previous (Position : Cursor) return Cursor is
     (if Position.Node = null then No_Element
      else To_Cursor
        (Position.Data, Implementation.Previous (Position.Node)));

   procedure Previous (Position : in out Cursor) is
   begin
      Position := Previous (Position);
   end Previous;

   function Floor (Container : Set; Item : Element_Type) return Cursor is
     (To_Cursor (Container.Data, Implementation.Floor (Container.Data, Item)));

   function Ceiling (Container : Set; Item : Element_Type) return Cursor is
     (To_Cursor
        (Container.Data, Implementation.Ceiling (Container.Data, Item)));

   function Find (Container : Set; Item : Element_Type) return Cursor is
     (To_Cursor (Container.Data, Implementation.Find (Container.Data, Item)));

   function Contains (Container : Set; Item : Element_Type) return Boolean is
     (Implementation.Find (Container.Data, Item) /= null);

   ---------------
   -- Iteration --
   ---------------

   procedure Iterate
     (Container : Set;
      Process : not null access procedure (Position : Cursor)) is
      Position : Cursor := First (Container);
      Mark : Tampering.Mark;
   begin
      if Container.Data /= null then
         Mark.Start (Container.Data.Counts'Access);
      end if;
      while Has_Element (Position) loop
         Process (Position);
         Position := Next (Position);
      end loop;
   end Iterate;

   procedure Reverse_Iterate
     (Container : Set;
      Process : not null access procedure (Position : Cursor)) is
      Position : Cursor := Last (Container);
      Mark : Tampering.Mark;
   begin
      if Container.Data /= null then
         Mark.Start (Container.Data.Counts'Access);
      end if;
      while Has_Element (Position) loop
         Process (Position);
         Position := Previous (Position);
      end loop;
   end Reverse_Iterate;

   function Iterate (Container : Set)
     return Set_Iterator_Interfaces.Parallel_Reversible_Iterator'Class is
   begin
      return Result : Iterator do
         Result.Data := Data_Of (Container);
         Result.Mark.Start (Result.Data.Counts'Access);
      end return;
   end Iterate;

   function Iterate (Container : Set; Start : Cursor)
     return Set_Iterator_Interfaces.Reversible_Iterator'Class is
   begin
      Check_Cursor (Container, Start);
      return Result : Iterator do
         Result.Data := Container.Data;
         Result.Start := Start.Node;
         Result.Mark.Start (Result.Data.Counts'Access);
      end return;
   end Iterate;

   function First (Object : Iterator) return Cursor is
     (To_Cursor
        (Object.Data,
         (if Object.Start /= null then Object.Start
          else Implementation.First (Object.Data))));

   function Next (Object : Iterator; Position : Cursor) return Cursor is
     (Next (Position));

   function Last (Object : Iterator) return Cursor is
     (To_Cursor
        (Object.Data,
         (if Object.Start /= null then Object.Start
          else Implementation.Last (Object.Data))));

   function Previous (Object : Iterator; Position : Cursor) return Cursor is
     (Previous (Position));

   --  These have the container as a parameter as well

   function Has_Element (Container : Set; Position : Cursor) return Boolean is
     (Position.Data = Container.Data and then Has_Element (Position));

   procedure Check_Is_Within (Container : Set; Position : Cursor) is
   --  Check that Position is No_Element or designates an element of Container
   begin
      if Position /= No_Element then
         Check_Cursor (Container, Position);
      end if;
   end Check_Is_Within;

   function Element
     (Container : Set; Position : Cursor) return Element_Type is
   begin
      Check_Cursor (Container, Position);
      return Element (Position);
   end Element;

   procedure Query_Element
     (Container : Set; Position : Cursor;
      Process : not null access procedure (Element : Element_Type)) is
   begin
      Check_Cursor (Container, Position);
      Query_Element (Position, Process);
   end Query_Element;

   function Next (Container : Set; Position : Cursor) return Cursor is
   begin
      Check_Is_Within (Container, Position);
      return Next (Position);
   end Next;

   procedure Next (Container : Set; Position : in out Cursor) is
   begin
      Position := Next (Container, Position);
   end Next;

   function Previous (Container : Set; Position : Cursor) return Cursor is
   begin
      Check_Is_Within (Container, Position);
      return Previous (Position);
   end Previous;

   procedure Previous (Container : Set; Position : in out Cursor) is
   begin
      Position := Previous (Container, Position);
   end Previous;

   function "<" (Left : Cursor; Right : Element_Type) return Boolean is
   begin
      Check_Cursor (Left);
      return Left.Node.Key.all < Right;
   end "<";

   function ">" (Left : Cursor; Right : Element_Type) return Boolean is
   begin
      Check_Cursor (Left);
      return Right < Left.Node.Key.all;
   end ">";

   function "<" (Left : Element_Type; Right : Cursor) return Boolean is
     (Right > Left);

   function ">" (Left : Element_Type; Right : Cursor) return Boolean is
     (Right < Left);

   package body Generic_Keys is

      procedure Free is new Ada.Unchecked_Deallocation (Key_Type, Old_Key);

      function Same_Key (Left, Right : Key_Type) return Boolean is
        (Equivalent_Keys (Left, Right));

      function Equivalent_Keys (Left, Right : Key_Type) return Boolean is
        (not (Left < Right) and then not (Right < Left));

      function Node_Above
        (T : Implementation.Table_Access; Key : Key_Type)
         return Implementation.Node_Access
      is
      --  Return the first node whose key is not less than Key
         Next   : Implementation.Node_Access :=
           (if T = null then null else T.Root);
         Result : Implementation.Node_Access;
      begin
         while Next /= null loop
            if Generic_Keys.Key (Next.Key.all) < Key then
               Next := Next.Right;
            else
               Result := Next;
               Next := Next.Left;
            end if;
         end loop;
         return Result;
      end Node_Above;

      function Search
        (T : Implementation.Table_Access; Key : Key_Type)
         return Implementation.Node_Access
      is
         Result : constant Implementation.Node_Access := Node_Above (T, Key);
      begin
         return
           (if Result = null
              or else Key < Generic_Keys.Key (Result.Key.all)
            then null else Result);
      end Search;

      function Find_Node
        (Container : Set; Key : Key_Type) return Implementation.Node_Access is
      --  Raise Constraint_Error if it is not there
         Result : constant Implementation.Node_Access :=
           Search (Container.Data, Key);
      begin
         if Result = null then
            raise Constraint_Error with "key not in set";
         end if;
         return Result;
      end Find_Node;

      function Key (Position : Cursor) return Key_Type is
      begin
         Check_Cursor (Position);
         return Key (Position.Node.Key.all);
      end Key;

      function Key (Container : Set; Position : Cursor) return Key_Type is
      begin
         Check_Cursor (Container, Position);
         return Key (Position.Node.Key.all);
      end Key;

      function Element
        (Container : Set; Key : Key_Type) return Element_Type is
        (Find_Node (Container, Key).Key.all);

      procedure Replace
        (Container : in out Set; Key : Key_Type; New_Item : Element_Type) is
      begin
         Check_Cursors (Container);
         Replace_Element
           (Container, (Container.Data, Find_Node (Container, Key)),
            New_Item);
      end Replace;

      procedure Exclude (Container : in out Set; Key : Key_Type) is
         Node : constant Implementation.Node_Access :=
           Search (Container.Data, Key);
      begin
         Check_Cursors (Container);
         if Node /= null then
            Implementation.Delete (Container.Data, Node);
         end if;
      end Exclude;

      procedure Delete (Container : in out Set; Key : Key_Type) is
      begin
         Check_Cursors (Container);
         Implementation.Delete (Container.Data, Find_Node (Container, Key));
      end Delete;

      function Find (Container : Set; Key : Key_Type) return Cursor is
        (To_Cursor (Container.Data, Search (Container.Data, Key)));

      function Contains (Container : Set; Key : Key_Type) return Boolean is
        (Search (Container.Data, Key) /= null);

      procedure Check_Key
        (Data : Implementation.Table_Access;
         Node : Implementation.Node_Access; Key : Key_Type) is
      --  Check that Node still has the given key, or else delete it
      begin
         if not Same_Key (Key, Generic_Keys.Key (Node.Key.all)) then
            Implementation.Delete (Data, Node);
            raise Program_Error with "the key of the element has changed";
         end if;
      end Check_Key;

      procedure Update_Element_Preserving_Key
        (Container : in out Set; Position : Cursor;
         Process : not null access procedure
           (Element : in out Element_Type)) is
      begin
         Check_Cursor (Container, Position);
         declare
            Saved : constant Key_Type := Key (Position);
         begin
            declare
               Mark : Tampering.Mark;
            begin
               Mark.Start (Container.Data.Counts'Access);
               Process (Position.Node.Key.all);
            end;
            Check_Key (Container.Data, Position.Node, Saved);
         end;
      end Update_Element_Preserving_Key;

      overriding procedure Finalize (Object : in out Key_Check) is
      begin
         if Object.Key /= null then
            declare
               Saved : constant Key_Type := Object.Key.all;
            begin
               Free (Object.Key);
               Check_Key (Object.Data, Object.Node, Saved);
            end;
         end if;
      end Finalize;

      function Reference_Preserving_Key
        (Container : in out Set; Position : Cursor) return Reference_Type is
      begin
         Check_Cursor (Container, Position);
         return Result : Reference_Type do
            Result.Element := Position.Node.Key;
            Result.Check.Data := Container.Data;
            Result.Check.Node := Position.Node;
            Result.Check.Key := new Key_Type'(Key (Position));
            Result.Mark.Start (Container.Data.Counts'Access);
         end return;
      end Reference_Preserving_Key;

      function Constant_Reference
        (Container : Set; Key : Key_Type) return Constant_Reference_Type is
        (Constant_Reference
           (Container, Cursor'(Container.Data, Find_Node (Container, Key))));

      function Reference_Preserving_Key
        (Container : in out Set; Key : Key_Type) return Reference_Type is
        (Reference_Preserving_Key
           (Container, Cursor'(Container.Data, Find_Node (Container, Key))));

      function Floor (Container : Set; Key : Key_Type) return Cursor is
         Next   : Implementation.Node_Access :=
           (if Container.Data = null then null else Container.Data.Root);
         Result : Implementation.Node_Access;
      begin
         while Next /= null loop
            if Key < Generic_Keys.Key (Next.Key.all) then
               Next := Next.Left;
            else
               Result := Next;
               Next := Next.Right;
            end if;
         end loop;
         return To_Cursor (Container.Data, Result);
      end Floor;

      function Ceiling (Container : Set; Key : Key_Type) return Cursor is
        (To_Cursor (Container.Data, Node_Above (Container.Data, Key)));

   end Generic_Keys;

   procedure Put_Image
     (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      Arg    : in Set)
   is
      Position : Cursor := First (Arg);
      Is_First : Boolean := True;
   begin
      Buffer.Put ("[");
      while Has_Element (Position) loop
         if not Is_First then
            Buffer.Put (", ");
         end if;
         Is_First := False;
         Element_Type'Put_Image (Buffer, Element (Position));
         Position := Next (Position);
      end loop;
      Buffer.Put ("]");
   end Put_Image;

   -------------
   -- Streams --
   -------------

   --  Instances of the bounded and unbounded container use the same format,
   --  RM A.18.19 (12/3 .. 15/3)

   procedure Add_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in out Set; Count : Count_Type)
   is
   begin
      for I in 1 .. Count loop
         Insert (Item, Element_Type'Input (Stream));
      end loop;
   end Add_Items;

   procedure Read_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Set)
   is
      Count : Count_Type;
   begin
      Clear (Item);
      Count_Type'Read (Stream, Count);
      Add_Items (Stream, Item, Count);
   end Read_Items;

   procedure Write_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in Set)
   is
      Position : Cursor := First (Item);
   begin
      Count_Type'Write (Stream, Length (Item));
      while Has_Element (Position) loop
         Element_Type'Output (Stream, Element (Position));
         Next (Position);
      end loop;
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
        Ada.Unchecked_Deallocation (Ordered_Sets.Set, Owned_Access);

      overriding procedure Initialize (Container : in out Set) is
      begin
         Container.Mark.Start
           (Data_Of (Container.Base.all).Counts'Access, With_Elements => True);
      end Initialize;

      overriding procedure Finalize (Container : in out Set) is
      begin
         Container.Mark.Stop;
         if Container.Owned /= null then
            Free (Container.Owned);
         end if;
      end Finalize;

      function Copy (Source : Ordered_Sets.Set) return Set is
         New_Base : constant Owned_Access :=
           new Ordered_Sets.Set'(Source);
      begin
         return Result : Set (New_Base) do
            Result.Owned := New_Base;
         end return;
      end Copy;

      function Empty_Set return Set is
        (Copy (Ordered_Sets.Empty_Set));

      procedure Assign
        (Target : in out Ordered_Sets.Set; Source : Set) is
      begin
         Ordered_Sets.Assign (Target, Source.Base.all);
      end Assign;

      function No_Element return Cursor is
        (Outer => Ordered_Sets.No_Element);

      function Has_Element (Position : Cursor) return Boolean is
        (Ordered_Sets.Has_Element (Position.Outer));

      function Has_Element
        (Container : Set; Position : Cursor) return Boolean is
        (Ordered_Sets.Has_Element (Container.Base.all, Position.Outer));

      function Constant_Reference
        (Container : Set; Position : Cursor)
         return Constant_Reference_Type is
      begin
         Check_Cursor (Container.Base.all, Position.Outer);
         return (Element => Position.Outer.Node.Key);
      end Constant_Reference;

      type Iterator is limited new
        Set_Iterator_Interfaces.Parallel_Reversible_Iterator with
      record
         Inner : Ordered_Sets.Iterator;
      end record;
      overriding function First (Object : Iterator) return Cursor is
        (Outer => First (Object.Inner));
      overriding function Next
        (Object : Iterator; Position : Cursor) return Cursor is
        (Outer => Next (Object.Inner, Position.Outer));
      overriding function Last (Object : Iterator) return Cursor is
        (Outer => Last (Object.Inner));
      overriding function Previous
        (Object : Iterator; Position : Cursor) return Cursor is
        (Outer => Previous (Object.Inner, Position.Outer));
      overriding function Is_Split (Object : Iterator) return Boolean is
        (Is_Split (Object.Inner));
      overriding procedure Split_Into_Chunks
        (Object     : in out Iterator;
         Max_Chunks : in     Set_Iterator_Interfaces.Chunk_Index);
      overriding function Chunk_Count
        (Object : Iterator) return Set_Iterator_Interfaces.Chunk_Index is
        (Chunk_Count (Object.Inner));
      overriding function First
        (Object : Iterator;
         Chunk  : Set_Iterator_Interfaces.Chunk_Index) return Cursor is
        (Outer => First (Object.Inner, Chunk));
      overriding function Next
        (Object   : Iterator;
         Position : Cursor;
         Chunk    : Set_Iterator_Interfaces.Chunk_Index) return Cursor is
        (Outer => Next (Object.Inner, Position.Outer, Chunk));

      overriding procedure Split_Into_Chunks
        (Object     : in out Iterator;
         Max_Chunks : in     Set_Iterator_Interfaces.Chunk_Index) is
      begin
         Split_Into_Chunks (Object.Inner, Max_Chunks);
      end Split_Into_Chunks;

      function "=" (Left, Right : Set) return Boolean is
        (Ordered_Sets."=" (Left.Base.all, Right.Base.all));

      function Equivalent_Sets (Left, Right : Set) return Boolean is
        (Ordered_Sets.Equivalent_Sets (Left.Base.all, Right.Base.all));

      function Empty return Set is
        (Copy (Ordered_Sets.Empty));

      function To_Set (New_Item : Element_Type) return Set is
        (Copy (Ordered_Sets.To_Set (New_Item)));

      function Length (Container : Set) return Count_Type is
        (Ordered_Sets.Length (Container.Base.all));

      function Is_Empty (Container : Set) return Boolean is
        (Ordered_Sets.Is_Empty (Container.Base.all));

      function Element
        (Container : Set; Position : Cursor) return Element_Type is
        (Ordered_Sets.Element (Container.Base.all, Position.Outer));

      procedure Query_Element
        (Container : Set; Position : Cursor;
         Process : not null access procedure (Element : Element_Type)) is
      begin
         Ordered_Sets.Query_Element
           (Container.Base.all, Position.Outer, Process);
      end Query_Element;

      function Union (Left, Right : Set) return Set is
        (Copy (Ordered_Sets.Union (Left.Base.all, Right.Base.all)));

      function Intersection (Left, Right : Set) return Set is
        (Copy (Ordered_Sets.Intersection (Left.Base.all, Right.Base.all)));

      function Difference (Left, Right : Set) return Set is
        (Copy (Ordered_Sets.Difference (Left.Base.all, Right.Base.all)));

      function Symmetric_Difference (Left, Right : Set) return Set is
        (Copy (Ordered_Sets.Symmetric_Difference
           (Left.Base.all, Right.Base.all)));

      function Overlap (Left, Right : Set) return Boolean is
        (Ordered_Sets.Overlap (Left.Base.all, Right.Base.all));

      function Is_Subset (Subset : Set; Of_Set : Set) return Boolean is
        (Ordered_Sets.Is_Subset (Subset.Base.all, Of_Set.Base.all));

      function First (Container : Set) return Cursor is
        (Outer => Ordered_Sets.First (Container.Base.all));

      function First_Element (Container : Set) return Element_Type is
        (Ordered_Sets.First_Element (Container.Base.all));

      function Last (Container : Set) return Cursor is
        (Outer => Ordered_Sets.Last (Container.Base.all));

      function Last_Element (Container : Set) return Element_Type is
        (Ordered_Sets.Last_Element (Container.Base.all));

      function Next (Container : Set; Position : Cursor) return Cursor is
        (Outer => Ordered_Sets.Next (Container.Base.all, Position.Outer));

      procedure Next (Container : Set; Position : in out Cursor) is
      begin
         Ordered_Sets.Next (Container.Base.all, Position.Outer);
      end Next;

      function Previous (Container : Set; Position : Cursor) return Cursor is
        (Outer => Ordered_Sets.Previous (Container.Base.all, Position.Outer));

      procedure Previous (Container : Set; Position : in out Cursor) is
      begin
         Ordered_Sets.Previous (Container.Base.all, Position.Outer);
      end Previous;

      function Find (Container : Set; Item : Element_Type) return Cursor is
        (Outer => Ordered_Sets.Find (Container.Base.all, Item));

      function Floor (Container : Set; Item : Element_Type) return Cursor is
        (Outer => Ordered_Sets.Floor (Container.Base.all, Item));

      function Ceiling (Container : Set; Item : Element_Type) return Cursor is
        (Outer => Ordered_Sets.Ceiling (Container.Base.all, Item));

      function Contains (Container : Set;
      Item : Element_Type) return Boolean is
        (Ordered_Sets.Contains (Container.Base.all, Item));

      procedure Iterate
        (Container : Set;
         Process : not null access procedure (Position : Cursor)) is

         procedure Visit (Position : Ordered_Sets.Cursor) is
         begin
            Process ((Outer => Position));
         end Visit;
      begin
         Ordered_Sets.Iterate (Container.Base.all, Visit'Access);
      end Iterate;

      procedure Reverse_Iterate
        (Container : Set;
         Process : not null access procedure (Position : Cursor)) is

         procedure Visit (Position : Ordered_Sets.Cursor) is
         begin
            Process ((Outer => Position));
         end Visit;
      begin
         Ordered_Sets.Reverse_Iterate (Container.Base.all, Visit'Access);
      end Reverse_Iterate;

      function Iterate (Container : Set)
        return Set_Iterator_Interfaces.Parallel_Reversible_Iterator'Class
      is
      begin
         return Result : Iterator do
            Result.Inner.Data := Container.Base.Data;
         end return;
      end Iterate;

      function Iterate (Container : Set; Start : Cursor)
        return Set_Iterator_Interfaces.Reversible_Iterator'Class
      is
      begin
         Check_Cursor (Container.Base.all, Start.Outer);
         return Result : Iterator do
            Result.Inner.Data := Container.Base.Data;
            Result.Inner.Start := Start.Outer.Node;
         end return;
      end Iterate;

   end Stable;

   --  End of the text written by make_stable_containers.py

end Ada.Containers.Ordered_Sets;
