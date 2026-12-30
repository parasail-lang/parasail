with Ada.Unchecked_Deallocation;

package body Ada.Containers.Doubly_Linked_Lists is

   procedure Free is new
     Ada.Unchecked_Deallocation (Element_Type, Element_Access);
   procedure Free is new
     Ada.Unchecked_Deallocation (List_Data, Data_Access);

   procedure Check_Cursor (Position : Cursor) is
   begin
      if Position.Ptr = null then
         raise Constraint_Error with "Position cursor has no element";
      elsif Position.Ptr.Is_Deleted then
         raise Program_Error with "Position cursor is invalid";
      end if;
   end Check_Cursor;

   procedure Check_Cursor (Container : List; Position : Cursor) is
   begin
      Check_Cursor (Position);
      if Position.Data /= Container.Data then
         raise Program_Error with
           "Position cursor denotes wrong container";
      end if;
   end Check_Cursor;

   procedure Check_Before (Container : List; Before : Cursor) is
   begin
      if Before.Ptr /= null then
         Check_Cursor (Container, Before);
      end if;
   end Check_Before;

   procedure Check_Room (Container : List; Count : Count_Type) is
   --  Raise an exception if Count elements cannot be added
   begin
      if Count > Count_Type'Last - Length (Container) then
         raise Constraint_Error with "Too many elements";
      end if;
   end Check_Room;

   function Cursor_To (Data : Data_Access; Node : Node_Access)
     return Cursor is
     (if Node = null then No_Element else (Data, Node));

   procedure Link (Data : Data_Access; Before, Item : Node_Access) is
   --  Add Item in front of Before, or at the end if that is null
      After : Node_Access;
   begin
      if Before = null then
         After := Data.Last;
         Data.Last := Item;
      else
         After := Before.Prev;
         Before.Prev := Item;
      end if;
      Item.Next := Before;
      Item.Prev := After;
      if After = null then
         Data.First := Item;
      else
         After.Next := Item;
      end if;
      Data.Length := Data.Length + 1;
   end Link;

   procedure Unlink (Data : Data_Access; Item : Node_Access) is
   begin
      if Item.Prev = null then
         Data.First := Item.Next;
      else
         Item.Prev.Next := Item.Next;
      end if;
      if Item.Next = null then
         Data.Last := Item.Prev;
      else
         Item.Next.Prev := Item.Prev;
      end if;
      Data.Length := Data.Length - 1;
   end Unlink;

   ---------------
   -- Tampering --
   ---------------

   function Is_Definite return Boolean is (Element_Type'Definite);

   function Tampering_With_Cursors_Prohibited
     (Container : List) return Boolean is
     (Container.Data /= null
      and then Tampering.Cursors_Prohibited (Container.Data.Counts));

   function Tampering_With_Elements_Prohibited
     (Container : List) return Boolean is
     (not Is_Definite and then Container.Data /= null
      and then Tampering.Elements_Prohibited (Container.Data.Counts));

   procedure Check_Cursors (Container : List) is
   begin
      if Container.Data /= null then
         Tampering.Check_Cursors (Container.Data.Counts);
      end if;
   end Check_Cursors;

   procedure Check_Elements (Container : List) is
   begin
      if Container.Data /= null and then not Is_Definite then
         Tampering.Check_Elements (Container.Data.Counts);
      end if;
   end Check_Elements;

   function Has_References (Container : List) return Boolean is
     (Tampering.Elements_Prohibited (Container.Data.Counts));
   --  Return True if there might be a reference to an element, so that the
   --  elements, which are then of a definite type, have to stay in place

   type Constant_Access is access constant List;
   type Variable_Access is access all List;
   function To_Variable (Ptr : Constant_Access) return Variable_Access
     with Import, External_Name => "#same_word";

   function Data_Of (Container : List) return Data_Access is
   --  Return the data, for an iterator.  An empty container might not have it
   --  yet.
   begin
      if Container.Data = null then
         To_Variable (Container'Unchecked_Access).Data :=
           new List_Data;
      end if;
      return Container.Data;
   end Data_Of;

   function Has_Element (Position : Cursor) return Boolean is
     (Position.Ptr /= null);

   overriding function "=" (Left, Right : List) return Boolean is
      L, R : Node_Access;
   begin
      if Left.Length /= Right.Length then
         return False;
      elsif Left.Length = 0 then
         return True;
      end if;
      L := Left.Data.First;
      R := Right.Data.First;
      while L /= null loop
         if not (L.Item.all = R.Item.all) then
            return False;
         end if;
         L := L.Next;
         R := R.Next;
      end loop;
      return True;
   end "=";

   function Empty_List return List is
      Result : List;
   begin
      return Result;
   end Empty_List;

   function Empty return List is
   begin
      return Result : List;
   end Empty;

   function Length (Container : List) return Count_Type is
     (if Container.Data = null then 0 else Container.Data.Length);

   function Is_Empty (Container : List) return Boolean is
     (Container.Length = 0);

   procedure Clear (Container : in out List) is
      Position : Node_Access;
   begin
      Check_Cursors (Container);
      if Container.Data = null then
         return;
      end if;
      Position := Container.Data.First;
      while Position /= null loop
         Free (Position.Item);
         Position.Is_Deleted := True;
         Position := Position.Next;
      end loop;
      Container.Data.First := null;
      Container.Data.Last := null;
      Container.Data.Length := 0;
   end Clear;

   overriding procedure Adjust (Container : in out List) is
      Source : constant Data_Access := Container.Data;
      Position : Node_Access;
   begin
      if Source /= null then
         Container.Data := new List_Data;
         Position := Source.First;
         while Position /= null loop
            Link (Container.Data, null,
                  new Node'(Item => new Element_Type'(Position.Item.all),
                            others => <>));
            Position := Position.Next;
         end loop;
      end if;
   end Adjust;

   overriding procedure Finalize (Container : in out List) is
   begin
      if Container.Data /= null then
         Clear (Container);
         Free (Container.Data);
      end if;
   end Finalize;

   function Element (Position : Cursor) return Element_Type is
   begin
      Check_Cursor (Position);
      return Position.Ptr.Item.all;
   end Element;

   procedure Replace_Element
     (Container : in out List; Position : Cursor; New_Item : Element_Type) is
   begin
      Check_Elements (Container);
      Check_Cursor (Container, Position);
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
      Check_Cursor (Position);
      Mark.Start (Position.Data.Counts'Access, With_Elements => True);
      Process (Position.Ptr.Item.all);
   end Query_Element;

   procedure Update_Element
     (Container : in out List; Position : Cursor;
      Process : not null access procedure (Element : in out Element_Type)) is
      Mark : Tampering.Mark;
   begin
      Check_Cursor (Container, Position);
      Mark.Start (Container.Data.Counts'Access, With_Elements => True);
      Process (Position.Ptr.Item.all);
   end Update_Element;

   function Constant_Reference
     (Container : List; Position : Cursor) return Constant_Reference_Type is
   begin
      Check_Cursor (Container, Position);
      return Result : Constant_Reference_Type do
         Result.Element := Position.Ptr.Item;
         Result.Mark.Start (Container.Data.Counts'Access);
      end return;
   end Constant_Reference;

   function Reference
     (Container : in out List; Position : Cursor) return Reference_Type is
   begin
      Check_Cursor (Container, Position);
      return Result : Reference_Type do
         Result.Element := Position.Ptr.Item;
         Result.Mark.Start (Container.Data.Counts'Access);
      end return;
   end Reference;

   procedure Assign (Target : in out List; Source : List) is
   begin
      Check_Cursors (Target);
      if Target.Data /= Source.Data then
         Target := Source;
      end if;
   end Assign;

   function Copy (Source : List) return List is (Source);

   procedure Move (Target : in out List; Source : in out List) is
   begin
      Check_Cursors (Target);
      Check_Cursors (Source);
      if Target.Data /= Source.Data then
         Clear (Target);
         if Target.Data /= null then
            Free (Target.Data);
         end if;
         Target.Data := Source.Data;
         Source.Data := null;
      end if;
   end Move;

   procedure Insert
     (Container : in out List; Before : Cursor; New_Item : Element_Type;
      Count : Count_Type := 1)
   is
      Position : Cursor;
   begin
      Check_Cursors (Container);
      Insert (Container, Before, New_Item, Position, Count);
   end Insert;

   procedure Prepare_Insert
     (Container : in out List; Before : Cursor; Count : Count_Type) is
   --  Check whether Count elements can be inserted
   begin
      Check_Cursors (Container);
      Check_Before (Container, Before);
      if Count > 0 then
         Check_Room (Container, Count);
         if Container.Data = null then
            Container.Data := new List_Data;
         end if;
      end if;
   end Prepare_Insert;

   procedure Insert
     (Container : in out List; Before : Cursor; New_Item : Element_Type;
      Position : out Cursor; Count : Count_Type := 1)
   is
      Item, First : Node_Access;
   begin
      Prepare_Insert (Container, Before, Count);
      for I in 1 .. Count loop
         Item := new Node'(Item => new Element_Type'(New_Item),
                           others => <>);
         Link (Container.Data, Before.Ptr, Item);
         if First = null then
            First := Item;
         end if;
      end loop;
      Position := (if First = null then Before else (Container.Data, First));
   end Insert;

   procedure Insert
     (Container : in out List; Before : Cursor;
      Position : out Cursor; Count : Count_Type := 1)
   is
      Item, First : Node_Access;
   begin
      Prepare_Insert (Container, Before, Count);
      for I in 1 .. Count loop
         Item := new Node'(Item => new Element_Type, others => <>);
         Link (Container.Data, Before.Ptr, Item);
         if First = null then
            First := Item;
         end if;
      end loop;
      Position := (if First = null then Before else (Container.Data, First));
   end Insert;

   procedure Prepend
     (Container : in out List; New_Item : Element_Type;
      Count : Count_Type := 1) is
   begin
      Check_Cursors (Container);
      Insert (Container, First (Container), New_Item, Count);
   end Prepend;

   procedure Append (Container : in out List; New_Item : Element_Type) is
   begin
      Check_Cursors (Container);
      Append (Container, New_Item, 1);
   end Append;

   procedure Append
     (Container : in out List; New_Item : Element_Type;
      Count : Count_Type) is
   begin
      Check_Cursors (Container);
      Insert (Container, No_Element, New_Item, Count);
   end Append;

   procedure Delete
     (Container : in out List; Position : in out Cursor;
      Count : Count_Type := 1)
   is
      Item : Node_Access := Position.Ptr;
      Following : Node_Access;
   begin
      Check_Cursors (Container);
      Check_Cursor (Container, Position);
      for I in 1 .. Count loop
         exit when Item = null;
         Following := Item.Next;
         Unlink (Container.Data, Item);
         Free (Item.Item);
         Item.Is_Deleted := True;
         Item := Following;
      end loop;
      Position := No_Element;
   end Delete;

   procedure Delete_First
     (Container : in out List; Count : Count_Type := 1)
   is
      Position : Cursor := First (Container);
   begin
      Check_Cursors (Container);
      if Has_Element (Position) and then Count > 0 then
         Delete (Container, Position, Count);
      end if;
   end Delete_First;

   procedure Delete_Last
     (Container : in out List; Count : Count_Type := 1)
   is
      Position : Cursor;
   begin
      Check_Cursors (Container);
      for I in 1 .. Count loop
         Position := Last (Container);
         exit when not Has_Element (Position);
         Delete (Container, Position);
      end loop;
   end Delete_Last;

   procedure Reverse_Elements (Container : in out List) is
      Position, Following : Node_Access;
   begin
      Check_Cursors (Container);
      if Container.Data = null then
         return;
      end if;
      Position := Container.Data.First;
      Container.Data.First := Container.Data.Last;
      Container.Data.Last := Position;
      while Position /= null loop
         Following := Position.Next;
         Position.Next := Position.Prev;
         Position.Prev := Following;
         Position := Following;
      end loop;
   end Reverse_Elements;

   procedure Swap (Container : in out List; I, J : Cursor) is
      Item : Element_Access;
   begin
      Check_Elements (Container);
      Check_Cursor (Container, I);
      Check_Cursor (Container, J);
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

   procedure Swap_Links (Container : in out List; I, J : Cursor) is
      After_I : Cursor;
   begin
      Check_Cursors (Container);
      Check_Cursor (Container, I);
      Check_Cursor (Container, J);
      if I.Ptr = J.Ptr then
         return;
      end if;
      After_I := Next (I);
      if After_I.Ptr = J.Ptr then
         Splice (Container, Before => I, Position => J);
      else
         Splice (Container, Before => J, Position => I);
         if After_I.Ptr = null or else After_I.Ptr /= J.Ptr then
            Splice (Container, Before => After_I, Position => J);
         end if;
      end if;
   end Swap_Links;

   procedure Splice
     (Target : in out List; Before : Cursor; Source : in out List)
   is
      Item : Node_Access;
   begin
      Check_Cursors (Target);
      Check_Cursors (Source);
      Check_Before (Target, Before);
      if Source.Data = null or else Target.Data = Source.Data then
         return;
      end if;
      Check_Room (Target, Length (Source));
      if Target.Data = null then
         Target.Data := new List_Data;
      end if;
      while Source.Data.First /= null loop
         Item := Source.Data.First;
         Unlink (Source.Data, Item);
         Link (Target.Data, Before.Ptr, Item);
      end loop;
   end Splice;

   procedure Splice
     (Target : in out List; Before : Cursor; Source : in out List;
      Position : in out Cursor) is
   begin
      Check_Cursors (Target);
      Check_Cursors (Source);
      Check_Before (Target, Before);
      Check_Cursor (Source, Position);
      if Target.Data = Source.Data then
         Splice (Target, Before, Position);
         return;
      end if;
      Check_Room (Target, 1);
      if Target.Data = null then
         Target.Data := new List_Data;
      end if;
      Unlink (Source.Data, Position.Ptr);
      Link (Target.Data, Before.Ptr, Position.Ptr);
      Position := (Target.Data, Position.Ptr);
   end Splice;

   procedure Splice
     (Container : in out List; Before : Cursor; Position : Cursor) is
   begin
      Check_Cursors (Container);
      Check_Before (Container, Before);
      Check_Cursor (Container, Position);
      if Before.Ptr = Position.Ptr
        or else Before.Ptr = Position.Ptr.Next
      then
         return;
      end if;
      Unlink (Container.Data, Position.Ptr);
      Link (Container.Data, Before.Ptr, Position.Ptr);
   end Splice;

   function First (Container : List) return Cursor is
     (if Container.Data = null then No_Element
      else Cursor_To (Container.Data, Container.Data.First));

   function First_Element (Container : List) return Element_Type is
     (Element (First (Container)));

   function Last (Container : List) return Cursor is
     (if Container.Data = null then No_Element
      else Cursor_To (Container.Data, Container.Data.Last));

   function Last_Element (Container : List) return Element_Type is
     (Element (Last (Container)));

   function Next (Position : Cursor) return Cursor is
     (if Position.Ptr = null then No_Element
      else Cursor_To (Position.Data, Position.Ptr.Next));

   function Previous (Position : Cursor) return Cursor is
     (if Position.Ptr = null then No_Element
      else Cursor_To (Position.Data, Position.Ptr.Prev));

   procedure Next (Position : in out Cursor) is
   begin
      Position := Next (Position);
   end Next;

   procedure Previous (Position : in out Cursor) is
   begin
      Position := Previous (Position);
   end Previous;

   function Find
     (Container : List; Item : Element_Type; Position : Cursor := No_Element)
      return Cursor
   is
      Result : Cursor := Position;
   begin
      if Has_Element (Position) then
         Check_Cursor (Container, Position);
      else
         Result := First (Container);
      end if;
      while Has_Element (Result) loop
         if Result.Ptr.Item.all = Item then
            return Result;
         end if;
         Result := Next (Result);
      end loop;
      return No_Element;
   end Find;

   function Reverse_Find
     (Container : List; Item : Element_Type; Position : Cursor := No_Element)
      return Cursor
   is
      Result : Cursor := Position;
   begin
      if Has_Element (Position) then
         Check_Cursor (Container, Position);
      else
         Result := Last (Container);
      end if;
      while Has_Element (Result) loop
         if Result.Ptr.Item.all = Item then
            return Result;
         end if;
         Result := Previous (Result);
      end loop;
      return No_Element;
   end Reverse_Find;

   function Contains (Container : List; Item : Element_Type) return Boolean is
     (Has_Element (Find (Container, Item)));

   procedure Iterate
     (Container : List;
      Process : not null access procedure (Position : Cursor))
   is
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
     (Container : List;
      Process : not null access procedure (Position : Cursor))
   is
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

   function Iterate (Container : List)
     return List_Iterator_Interfaces.Parallel_Reversible_Iterator'Class is
   begin
      return Result : Iterator do
         Result.Data := Data_Of (Container);
         Result.Mark.Start (Result.Data.Counts'Access);
      end return;
   end Iterate;

   function Iterate (Container : List; Start : Cursor)
     return List_Iterator_Interfaces.Reversible_Iterator'Class is
   begin
      Check_Cursor (Container, Start);
      return Result : Iterator do
         Result.Data := Container.Data;
         Result.Start := Start.Ptr;
         Result.Mark.Start (Result.Data.Counts'Access);
      end return;
   end Iterate;

   overriding function First (Object : Iterator) return Cursor is
     (if Object.Start /= null then (Object.Data, Object.Start)
      elsif Object.Data = null then No_Element
      else Cursor_To (Object.Data, Object.Data.First));

   overriding function Last (Object : Iterator) return Cursor is
     (if Object.Start /= null then (Object.Data, Object.Start)
      elsif Object.Data = null then No_Element
      else Cursor_To (Object.Data, Object.Data.Last));

   overriding function Next
     (Object : Iterator; Position : Cursor) return Cursor is
     (Next (Position));

   overriding function Previous
     (Object : Iterator; Position : Cursor) return Cursor is
     (Previous (Position));

   package body Generic_Sorting is

      function Is_Sorted (Container : List) return Boolean is
         Position : Cursor := First (Container);
         Following : Cursor;
      begin
         while Has_Element (Position) loop
            Following := Next (Position);
            if Has_Element (Following)
              and then Following.Ptr.Item.all < Position.Ptr.Item.all
            then
               return False;
            end if;
            Position := Following;
         end loop;
         return True;
      end Is_Sorted;

      procedure Sort (Container : in out List) is
      --  A merge sort, which is stable
         Half : List;
         Item : Node_Access;
      begin
         Check_Cursors (Container);
         if Container.Length < 2 then
            return;
         end if;
         Half.Data := new List_Data;
         for I in 1 .. Container.Length / 2 loop
            Item := Container.Data.Last;
            Unlink (Container.Data, Item);
            Link (Half.Data, Half.Data.First, Item);
         end loop;
         Sort (Container);
         Sort (Half);
         Merge (Container, Half);
      end Sort;

      procedure Merge (Target : in out List; Source : in out List) is
         Before, Item : Node_Access;
      begin
         Check_Cursors (Target);
         Check_Cursors (Source);
         if Source.Length = 0 then
            return;
         elsif Target.Data = Source.Data then
            raise Program_Error with "Target and Source are the same list";
         end if;
         Check_Room (Target, Length (Source));
         if Target.Data = null then
            Target.Data := new List_Data;
         end if;
         Before := Target.Data.First;
         while Source.Data.First /= null loop
            Item := Source.Data.First;
            while Before /= null
              and then not (Item.Item.all < Before.Item.all)
            loop
               Before := Before.Next;
            end loop;
            Unlink (Source.Data, Item);
            Link (Target.Data, Before, Item);
         end loop;
      end Merge;

   end Generic_Sorting;

   --  These have the container as a parameter as well

   function Has_Element (Container : List; Position : Cursor) return Boolean is
     (Position.Data = Container.Data and then Has_Element (Position));

   procedure Check_Is_Within (Container : List; Position : Cursor) is
   --  Check that Position is No_Element or designates an element of Container
   begin
      if Position /= No_Element then
         Check_Cursor (Container, Position);
      end if;
   end Check_Is_Within;

   function Element
     (Container : List; Position : Cursor) return Element_Type is
   begin
      Check_Cursor (Container, Position);
      return Element (Position);
   end Element;

   procedure Query_Element
     (Container : List; Position : Cursor;
      Process : not null access procedure (Element : Element_Type)) is
   begin
      Check_Cursor (Container, Position);
      Query_Element (Position, Process);
   end Query_Element;

   function Next (Container : List; Position : Cursor) return Cursor is
   begin
      Check_Is_Within (Container, Position);
      return Next (Position);
   end Next;

   procedure Next (Container : List; Position : in out Cursor) is
   begin
      Position := Next (Container, Position);
   end Next;

   function Previous (Container : List; Position : Cursor) return Cursor is
   begin
      Check_Is_Within (Container, Position);
      return Previous (Position);
   end Previous;

   procedure Previous (Container : List; Position : in out Cursor) is
   begin
      Position := Previous (Container, Position);
   end Previous;

   procedure Put_Image
     (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      Arg    : in List)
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
      Item   : in out List; Count : Count_Type)
   is
   begin
      for I in 1 .. Count loop
         Append (Item, Element_Type'Input (Stream));
      end loop;
   end Add_Items;

   procedure Read_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out List)
   is
      Count : Count_Type;
   begin
      Clear (Item);
      Count_Type'Read (Stream, Count);
      Add_Items (Stream, Item, Count);
   end Read_Items;

   procedure Write_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in List)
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
        Ada.Unchecked_Deallocation (Doubly_Linked_Lists.List, Owned_Access);

      overriding procedure Initialize (Container : in out List) is
      begin
         Container.Mark.Start
           (Data_Of (Container.Base.all).Counts'Access, With_Elements => True);
      end Initialize;

      overriding procedure Finalize (Container : in out List) is
      begin
         Container.Mark.Stop;
         if Container.Owned /= null then
            Free (Container.Owned);
         end if;
      end Finalize;

      function Copy (Source : Doubly_Linked_Lists.List) return List is
         New_Base : constant Owned_Access :=
           new Doubly_Linked_Lists.List'(Source);
      begin
         return Result : List (New_Base) do
            Result.Owned := New_Base;
         end return;
      end Copy;

      function Empty_List return List is
        (Copy (Doubly_Linked_Lists.Empty_List));

      procedure Assign
        (Target : in out Doubly_Linked_Lists.List; Source : List) is
      begin
         Doubly_Linked_Lists.Assign (Target, Source.Base.all);
      end Assign;

      function No_Element return Cursor is
        (Outer => Doubly_Linked_Lists.No_Element);

      function Has_Element (Position : Cursor) return Boolean is
        (Doubly_Linked_Lists.Has_Element (Position.Outer));

      function Has_Element
        (Container : List; Position : Cursor) return Boolean is
        (Doubly_Linked_Lists.Has_Element (Container.Base.all, Position.Outer));

      function Constant_Reference
        (Container : List; Position : Cursor)
         return Constant_Reference_Type is
      begin
         Check_Cursor (Container.Base.all, Position.Outer);
         return (Element => Position.Outer.Ptr.Item);
      end Constant_Reference;

      function Reference
        (Container : in out List; Position : Cursor)
         return Reference_Type is
      begin
         Check_Cursor (Container.Base.all, Position.Outer);
         return (Element => Position.Outer.Ptr.Item);
      end Reference;

      type Iterator is limited new
        List_Iterator_Interfaces.Parallel_Reversible_Iterator with
      record
         Inner : Doubly_Linked_Lists.Iterator;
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
         Max_Chunks : in     List_Iterator_Interfaces.Chunk_Index);
      overriding function Chunk_Count
        (Object : Iterator) return List_Iterator_Interfaces.Chunk_Index is
        (Chunk_Count (Object.Inner));
      overriding function First
        (Object : Iterator;
         Chunk  : List_Iterator_Interfaces.Chunk_Index) return Cursor is
        (Outer => First (Object.Inner, Chunk));
      overriding function Next
        (Object   : Iterator;
         Position : Cursor;
         Chunk    : List_Iterator_Interfaces.Chunk_Index) return Cursor is
        (Outer => Next (Object.Inner, Position.Outer, Chunk));

      overriding procedure Split_Into_Chunks
        (Object     : in out Iterator;
         Max_Chunks : in     List_Iterator_Interfaces.Chunk_Index) is
      begin
         Split_Into_Chunks (Object.Inner, Max_Chunks);
      end Split_Into_Chunks;

      function "=" (Left, Right : List) return Boolean is
        (Doubly_Linked_Lists."=" (Left.Base.all, Right.Base.all));

      function Empty return List is
        (Copy (Doubly_Linked_Lists.Empty));

      function Length (Container : List) return Count_Type is
        (Doubly_Linked_Lists.Length (Container.Base.all));

      function Is_Empty (Container : List) return Boolean is
        (Doubly_Linked_Lists.Is_Empty (Container.Base.all));

      function Element
        (Container : List; Position : Cursor) return Element_Type is
        (Doubly_Linked_Lists.Element (Container.Base.all, Position.Outer));

      procedure Replace_Element
        (Container : in out List; Position : Cursor;
         New_Item : Element_Type) is
      begin
         Doubly_Linked_Lists.Replace_Element
           (Container.Base.all, Position.Outer, New_Item);
      end Replace_Element;

      procedure Query_Element
        (Container : List; Position : Cursor;
         Process : not null access procedure (Element : Element_Type)) is
      begin
         Doubly_Linked_Lists.Query_Element
           (Container.Base.all, Position.Outer, Process);
      end Query_Element;

      procedure Update_Element
        (Container : in out List; Position : Cursor;
         Process : not null access procedure
           (Element : in out Element_Type)) is
      begin
         Doubly_Linked_Lists.Update_Element
           (Container.Base.all, Position.Outer, Process);
      end Update_Element;

      procedure Swap (Container : in out List; I, J : Cursor) is
      begin
         Doubly_Linked_Lists.Swap (Container.Base.all, I.Outer, J.Outer);
      end Swap;

      function First (Container : List) return Cursor is
        (Outer => Doubly_Linked_Lists.First (Container.Base.all));

      function First_Element (Container : List) return Element_Type is
        (Doubly_Linked_Lists.First_Element (Container.Base.all));

      function Last (Container : List) return Cursor is
        (Outer => Doubly_Linked_Lists.Last (Container.Base.all));

      function Last_Element (Container : List) return Element_Type is
        (Doubly_Linked_Lists.Last_Element (Container.Base.all));

      function Next (Container : List; Position : Cursor) return Cursor is
        (Outer => Doubly_Linked_Lists.Next
          (Container.Base.all, Position.Outer));

      procedure Next (Container : List; Position : in out Cursor) is
      begin
         Doubly_Linked_Lists.Next (Container.Base.all, Position.Outer);
      end Next;

      function Previous (Container : List; Position : Cursor) return Cursor is
        (Outer => Doubly_Linked_Lists.Previous
           (Container.Base.all, Position.Outer));

      procedure Previous (Container : List; Position : in out Cursor) is
      begin
         Doubly_Linked_Lists.Previous (Container.Base.all, Position.Outer);
      end Previous;

      function Find
        (Container : List; Item : Element_Type;
         Position : Cursor := No_Element)
         return Cursor is
        (Outer => Doubly_Linked_Lists.Find
           (Container.Base.all, Item, Position.Outer));

      function Reverse_Find
        (Container : List; Item : Element_Type;
         Position : Cursor := No_Element)
         return Cursor is
        (Outer => Doubly_Linked_Lists.Reverse_Find
           (Container.Base.all, Item, Position.Outer));

      function Contains (Container : List;
      Item : Element_Type) return Boolean is
        (Doubly_Linked_Lists.Contains (Container.Base.all, Item));

      procedure Iterate
        (Container : List;
         Process : not null access procedure (Position : Cursor)) is

         procedure Visit (Position : Doubly_Linked_Lists.Cursor) is
         begin
            Process ((Outer => Position));
         end Visit;
      begin
         Doubly_Linked_Lists.Iterate (Container.Base.all, Visit'Access);
      end Iterate;

      procedure Reverse_Iterate
        (Container : List;
         Process : not null access procedure (Position : Cursor)) is

         procedure Visit (Position : Doubly_Linked_Lists.Cursor) is
         begin
            Process ((Outer => Position));
         end Visit;
      begin
         Doubly_Linked_Lists.Reverse_Iterate
           (Container.Base.all, Visit'Access);
      end Reverse_Iterate;

      function Iterate (Container : List)
        return List_Iterator_Interfaces.Parallel_Reversible_Iterator'Class
      is
      begin
         return Result : Iterator do
            Result.Inner.Data := Container.Base.Data;
         end return;
      end Iterate;

      function Iterate (Container : List; Start : Cursor)
        return List_Iterator_Interfaces.Reversible_Iterator'Class
      is
      begin
         Check_Cursor (Container.Base.all, Start.Outer);
         return Result : Iterator do
            Result.Inner.Data := Container.Base.Data;
            Result.Inner.Start := Start.Outer.Ptr;
         end return;
      end Iterate;

   end Stable;

   --  End of the text written by make_stable_containers.py

end Ada.Containers.Doubly_Linked_Lists;
