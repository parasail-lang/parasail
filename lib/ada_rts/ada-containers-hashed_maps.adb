with Ada.Unchecked_Deallocation;

package body Ada.Containers.Hashed_Maps is

   procedure Free is new Ada.Unchecked_Deallocation
     (Element_Type, Implementation.Element_Access);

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

   procedure Check_Cursor (Container : Map; Position : Cursor) is
   begin
      Check_Cursor (Position);
      if Position.Data /= Container.Data then
         raise Program_Error with
           "Position cursor designates wrong map";
      end if;
   end Check_Cursor;

   function Find_Key
     (Container : Map; Key : Key_Type) return Implementation.Node_Access is
   --  Raise Constraint_Error if it is not there
      Result : constant Implementation.Node_Access :=
        Implementation.Find (Container.Data, Key);
   begin
      if Result = null then
         raise Constraint_Error with "key not in map";
      end if;
      return Result;
   end Find_Key;

   ---------------
   -- Tampering --
   ---------------

   function Is_Definite return Boolean is (Element_Type'Definite);

   function Tampering_With_Cursors_Prohibited
     (Container : Map) return Boolean is
     (Implementation.Cursors_Prohibited (Container.Data));

   function Tampering_With_Elements_Prohibited
     (Container : Map) return Boolean is
     (not Is_Definite
      and then Implementation.Elements_Prohibited (Container.Data));

   procedure Check_Cursors (Container : Map) is
   begin
      Implementation.Check_Cursors (Container.Data);
   end Check_Cursors;

   procedure Check_Elements (Container : Map) is
   begin
      if not Is_Definite then
         Implementation.Check_Elements (Container.Data);
      end if;
   end Check_Elements;

   type Constant_Access is access constant Map;
   type Variable_Access is access all Map;
   function To_Variable (Ptr : Constant_Access) return Variable_Access
     with Import, External_Name => "#same_word";

   function Data_Of (Container : Map) return Implementation.Table_Access is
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
     (Container : in out Map; Key : Key_Type;
      Node : out Implementation.Node_Access; Inserted : out Boolean) is
   --  Add a node, unless there is one with an equivalent key
   begin
      Implementation.Insert (Container.Data, Key, Node, Inserted);
   end Add_Node;

   ----------------
   -- Life cycle --
   ----------------

   procedure Adjust (Container : in out Map) is
   begin
      Container.Data := Implementation.Copy (Container.Data);
   end Adjust;

   procedure Finalize (Container : in out Map) is
   begin
      Implementation.Free (Container.Data);
   end Finalize;

   function Empty_Map return Map is
   begin
      return Result : Map;
   end Empty_Map;

   function Empty (Capacity : Count_Type := 0) return Map is
   begin
      return Result : Map do
         if Capacity > 0 then
            Reserve_Capacity (Result, Capacity);
         end if;
      end return;
   end Empty;

   procedure Assign (Target : in out Map; Source : Map) is
   begin
      Check_Cursors (Target);
      if Target.Data /= Source.Data then
         Target := Source;
      end if;
   end Assign;

   function Copy (Source : Map; Capacity : Count_Type := 0) return Map is
   begin
      if Capacity /= 0 and then Capacity < Length (Source) then
         raise Capacity_Error with
           "Requested capacity is less than Source length";
      end if;
      return Result : Map := Source do
         if Capacity > 0 then
            Reserve_Capacity (Result, Capacity);
         end if;
      end return;
   end Copy;

   function Capacity (Container : Map) return Count_Type is
     (Count_Type (Implementation.Capacity (Container.Data)));

   procedure Reserve_Capacity
     (Container : in out Map; Capacity : Count_Type) is
   begin
      Check_Cursors (Container);
      Implementation.Reserve (Container.Data, Natural (Capacity));
   end Reserve_Capacity;

   procedure Move (Target : in out Map; Source : in out Map) is
   begin
      Check_Cursors (Target);
      Check_Cursors (Source);
      if Target.Data /= Source.Data then
         Implementation.Free (Target.Data);
         Target.Data := Source.Data;
         Source.Data := null;
      end if;
   end Move;

   function Length (Container : Map) return Count_Type is
     (Count_Type (Implementation.Length (Container.Data)));

   function Is_Empty (Container : Map) return Boolean is
     (Implementation.Length (Container.Data) = 0);

   procedure Clear (Container : in out Map) is
   begin
      Check_Cursors (Container);
      Implementation.Clear (Container.Data);
   end Clear;

   function "=" (Left, Right : Map) return Boolean is
      Next, Other : Implementation.Node_Access;
   begin
      if Length (Left) /= Length (Right) then
         return False;
      end if;
      Next := Implementation.First (Left.Data);
      while Next /= null loop
         Other := Implementation.Find (Right.Data, Next.Key.all);
         if Other = null or else not (Next.Element.all = Other.Element.all)
         then
            return False;
         end if;
         Next := Implementation.Next (Next);
      end loop;
      return True;
   end "=";

   --------------
   -- Elements --
   --------------

   function Key (Position : Cursor) return Key_Type is
   begin
      Check_Cursor (Position);
      return Position.Node.Key.all;
   end Key;

   function Element (Position : Cursor) return Element_Type is
   begin
      Check_Cursor (Position);
      return Position.Node.Element.all;
   end Element;

   function Element (Container : Map; Key : Key_Type) return Element_Type is
     (Find_Key (Container, Key).Element.all);

   procedure Set_Element
     (Container : Map; Node : Implementation.Node_Access;
      New_Item : Element_Type)
   is
      Old : Implementation.Element_Access := Node.Element;
   begin
      if Old /= null
        and then Implementation.Elements_Prohibited (Container.Data)
      then
         --  There might be a reference to the element, which is of a
         --  definite type, so it has to stay in place
         Old.all := New_Item;
         return;
      end if;
      Node.Element := new Element_Type'(New_Item);
      if Old /= null then
         Free (Old);
      end if;
   end Set_Element;

   procedure Replace_Element
     (Container : in out Map; Position : Cursor; New_Item : Element_Type) is
   begin
      Check_Elements (Container);
      Check_Cursor (Container, Position);
      Set_Element (Container, Position.Node, New_Item);
   end Replace_Element;

   procedure Query_Element
     (Position : Cursor;
      Process : not null access procedure
        (Key : Key_Type; Element : Element_Type)) is
      Mark : Tampering.Mark;
   begin
      Check_Cursor (Position);
      Mark.Start (Position.Data.Counts'Access, With_Elements => True);
      Process (Position.Node.Key.all, Position.Node.Element.all);
   end Query_Element;

   procedure Update_Element
     (Container : in out Map; Position : Cursor;
      Process : not null access procedure
        (Key : Key_Type; Element : in out Element_Type)) is
      Mark : Tampering.Mark;
   begin
      Check_Cursor (Container, Position);
      Mark.Start (Container.Data.Counts'Access, With_Elements => True);
      Process (Position.Node.Key.all, Position.Node.Element.all);
   end Update_Element;

   function Constant_Reference
     (Container : Map; Position : Cursor) return Constant_Reference_Type is
   begin
      Check_Cursor (Container, Position);
      return Result : Constant_Reference_Type do
         Result.Element := Position.Node.Element;
         Result.Mark.Start (Container.Data.Counts'Access);
      end return;
   end Constant_Reference;

   function Reference
     (Container : in out Map; Position : Cursor) return Reference_Type is
   begin
      Check_Cursor (Container, Position);
      return Result : Reference_Type do
         Result.Element := Position.Node.Element;
         Result.Mark.Start (Container.Data.Counts'Access);
      end return;
   end Reference;

   function Constant_Reference
     (Container : Map; Key : Key_Type) return Constant_Reference_Type is
   begin
      return Result : Constant_Reference_Type do
         Result.Element := Find_Key (Container, Key).Element;
         Result.Mark.Start (Container.Data.Counts'Access);
      end return;
   end Constant_Reference;

   function Reference
     (Container : in out Map; Key : Key_Type) return Reference_Type is
   begin
      return Result : Reference_Type do
         Result.Element := Find_Key (Container, Key).Element;
         Result.Mark.Start (Container.Data.Counts'Access);
      end return;
   end Reference;

   -------------------------
   -- Insertion, deletion --
   -------------------------

   procedure Insert
     (Container : in out Map; Key : Key_Type; New_Item : Element_Type;
      Position : out Cursor; Inserted : out Boolean) is
      Node : Implementation.Node_Access;
   begin
      Check_Cursors (Container);
      Add_Node (Container, Key, Node, Inserted);
      if Inserted then
         Set_Element (Container, Node, New_Item);
      end if;
      Position := To_Cursor (Container.Data, Node);
   end Insert;

   procedure Insert
     (Container : in out Map; Key : Key_Type; New_Item : Element_Type) is
      Position : Cursor;
      Inserted : Boolean;
   begin
      Check_Cursors (Container);
      Insert (Container, Key, New_Item, Position, Inserted);
      if not Inserted then
         raise Constraint_Error with "key already in map";
      end if;
   end Insert;

   procedure Include
     (Container : in out Map; Key : Key_Type; New_Item : Element_Type) is
      Node     : Implementation.Node_Access;
      Inserted : Boolean;
   begin
      Check_Cursors (Container);
      Add_Node (Container, Key, Node, Inserted);
      Set_Element (Container, Node, New_Item);
   end Include;

   procedure Replace
     (Container : in out Map; Key : Key_Type; New_Item : Element_Type) is
   begin
      Check_Elements (Container);
      Set_Element (Container, Find_Key (Container, Key), New_Item);
   end Replace;

   procedure Exclude (Container : in out Map; Key : Key_Type) is
      Node : constant Implementation.Node_Access :=
        Implementation.Find (Container.Data, Key);
   begin
      Check_Cursors (Container);
      if Node /= null then
         Implementation.Delete (Container.Data, Node);
      end if;
   end Exclude;

   procedure Delete (Container : in out Map; Key : Key_Type) is
   begin
      Check_Cursors (Container);
      Implementation.Delete (Container.Data, Find_Key (Container, Key));
   end Delete;

   procedure Delete (Container : in out Map; Position : in out Cursor) is
   begin
      Check_Cursors (Container);
      Check_Cursor (Container, Position);
      Implementation.Delete (Container.Data, Position.Node);
      Position := No_Element;
   end Delete;

   function Equivalent_Keys (Left, Right : Cursor) return Boolean is
   begin
      Check_Cursor (Left);
      Check_Cursor (Right);
      return Implementation.Equivalent
        (Left.Node.Key.all, Right.Node.Key.all);
   end Equivalent_Keys;

   function Has_Element (Position : Cursor) return Boolean is
     (Position.Node /= null);

   function First (Container : Map) return Cursor is
     (To_Cursor (Container.Data, Implementation.First (Container.Data)));

   function Next (Position : Cursor) return Cursor is
     (if Position.Node = null then No_Element
      else To_Cursor (Position.Data, Implementation.Next (Position.Node)));

   procedure Next (Position : in out Cursor) is
   begin
      Position := Next (Position);
   end Next;

   function Find (Container : Map; Key : Key_Type) return Cursor is
     (To_Cursor (Container.Data, Implementation.Find (Container.Data, Key)));

   function Contains (Container : Map; Key : Key_Type) return Boolean is
     (Implementation.Find (Container.Data, Key) /= null);

   ---------------
   -- Iteration --
   ---------------

   procedure Iterate
     (Container : Map;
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

   function Iterate (Container : Map)
     return Map_Iterator_Interfaces.Parallel_Iterator'Class is
   begin
      return Result : Iterator do
         Result.Data := Data_Of (Container);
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

   --  These have the container as a parameter as well

   function Has_Element (Container : Map; Position : Cursor) return Boolean is
     (Position.Data = Container.Data and then Has_Element (Position));

   procedure Check_Is_Within (Container : Map; Position : Cursor) is
   --  Check that Position is No_Element or designates an element of Container
   begin
      if Position /= No_Element then
         Check_Cursor (Container, Position);
      end if;
   end Check_Is_Within;

   function Element
     (Container : Map; Position : Cursor) return Element_Type is
   begin
      Check_Cursor (Container, Position);
      return Element (Position);
   end Element;

   procedure Query_Element
     (Container : Map; Position : Cursor;
      Process : not null access procedure
        (Key : Key_Type; Element : Element_Type)) is
   begin
      Check_Cursor (Container, Position);
      Query_Element (Position, Process);
   end Query_Element;

   function Next (Container : Map; Position : Cursor) return Cursor is
   begin
      Check_Is_Within (Container, Position);
      return Next (Position);
   end Next;

   procedure Next (Container : Map; Position : in out Cursor) is
   begin
      Position := Next (Container, Position);
   end Next;

   function Key (Container : Map; Position : Cursor) return Key_Type is
   begin
      Check_Cursor (Container, Position);
      return Key (Position);
   end Key;

   procedure Insert
     (Container : in out Map; Key : Key_Type;
      Position : out Cursor; Inserted : out Boolean) is
   begin
      Check_Cursors (Container);
      Add_Node (Container, Key, Position.Node, Inserted);
      if Inserted then
         Position.Node.Element := new Element_Type;
      end if;
      Position.Data := Container.Data;
   end Insert;

   function Equivalent_Keys
     (Left : Cursor; Right : Key_Type) return Boolean is
   begin
      Check_Cursor (Left);
      return Implementation.Equivalent (Left.Node.Key.all, Right);
   end Equivalent_Keys;

   function Equivalent_Keys
     (Left : Key_Type; Right : Cursor) return Boolean is
   begin
      Check_Cursor (Right);
      return Implementation.Equivalent (Left, Right.Node.Key.all);
   end Equivalent_Keys;

   procedure Put_Image
     (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      Arg    : in Map)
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
         Key_Type'Put_Image (Buffer, Key (Position));
         Buffer.Put (" => ");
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
      Item   : in out Map; Count : Count_Type)
   is
   begin
      for I in 1 .. Count loop
         declare
            Key : constant Key_Type := Key_Type'Input (Stream);
         begin
            Insert (Item, Key, Element_Type'Input (Stream));
         end;
      end loop;
   end Add_Items;

   procedure Read_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Map)
   is
      Count : Count_Type;
   begin
      Clear (Item);
      Count_Type'Read (Stream, Count);
      Add_Items (Stream, Item, Count);
   end Read_Items;

   procedure Write_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in Map)
   is
      Position : Cursor := First (Item);
   begin
      Count_Type'Write (Stream, Length (Item));
      while Has_Element (Position) loop
         Key_Type'Output (Stream, Key (Position));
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
        Ada.Unchecked_Deallocation (Hashed_Maps.Map, Owned_Access);

      overriding procedure Initialize (Container : in out Map) is
      begin
         Container.Mark.Start
           (Data_Of (Container.Base.all).Counts'Access, With_Elements => True);
      end Initialize;

      overriding procedure Finalize (Container : in out Map) is
      begin
         Container.Mark.Stop;
         if Container.Owned /= null then
            Free (Container.Owned);
         end if;
      end Finalize;

      function Copy (Source : Hashed_Maps.Map) return Map is
         New_Base : constant Owned_Access :=
           new Hashed_Maps.Map'(Source);
      begin
         return Result : Map (New_Base) do
            Result.Owned := New_Base;
         end return;
      end Copy;

      function Empty_Map return Map is
        (Copy (Hashed_Maps.Empty_Map));

      procedure Assign
        (Target : in out Hashed_Maps.Map; Source : Map) is
      begin
         Hashed_Maps.Assign (Target, Source.Base.all);
      end Assign;

      function No_Element return Cursor is
        (Outer => Hashed_Maps.No_Element);

      function Has_Element (Position : Cursor) return Boolean is
        (Hashed_Maps.Has_Element (Position.Outer));

      function Has_Element
        (Container : Map; Position : Cursor) return Boolean is
        (Hashed_Maps.Has_Element (Container.Base.all, Position.Outer));

      function Constant_Reference
        (Container : Map; Position : Cursor)
         return Constant_Reference_Type is
      begin
         Check_Cursor (Container.Base.all, Position.Outer);
         return (Element => Position.Outer.Node.Element);
      end Constant_Reference;

      function Reference
        (Container : in out Map; Position : Cursor)
         return Reference_Type is
      begin
         Check_Cursor (Container.Base.all, Position.Outer);
         return (Element => Position.Outer.Node.Element);
      end Reference;

      function Constant_Reference
        (Container : Map; Key : Key_Type)
         return Constant_Reference_Type is
      begin
         return (Element => Find_Key (Container.Base.all, Key).Element);
      end Constant_Reference;

      function Reference
        (Container : in out Map; Key : Key_Type)
         return Reference_Type is
      begin
         return (Element => Find_Key (Container.Base.all, Key).Element);
      end Reference;

      type Iterator is limited new
        Map_Iterator_Interfaces.Parallel_Iterator with
      record
         Inner : Hashed_Maps.Iterator;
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
         Max_Chunks : in     Map_Iterator_Interfaces.Chunk_Index);
      overriding function Chunk_Count
        (Object : Iterator) return Map_Iterator_Interfaces.Chunk_Index is
        (Chunk_Count (Object.Inner));
      overriding function First
        (Object : Iterator;
         Chunk  : Map_Iterator_Interfaces.Chunk_Index) return Cursor is
        (Outer => First (Object.Inner, Chunk));
      overriding function Next
        (Object   : Iterator;
         Position : Cursor;
         Chunk    : Map_Iterator_Interfaces.Chunk_Index) return Cursor is
        (Outer => Next (Object.Inner, Position.Outer, Chunk));

      overriding procedure Split_Into_Chunks
        (Object     : in out Iterator;
         Max_Chunks : in     Map_Iterator_Interfaces.Chunk_Index) is
      begin
         Split_Into_Chunks (Object.Inner, Max_Chunks);
      end Split_Into_Chunks;

      function "=" (Left, Right : Map) return Boolean is
        (Hashed_Maps."=" (Left.Base.all, Right.Base.all));

      function Empty (Capacity : Count_Type := 0) return Map is
        (Copy (Hashed_Maps.Empty (Capacity)));

      function Capacity (Container : Map) return Count_Type is
        (Hashed_Maps.Capacity (Container.Base.all));

      function Length (Container : Map) return Count_Type is
        (Hashed_Maps.Length (Container.Base.all));

      function Is_Empty (Container : Map) return Boolean is
        (Hashed_Maps.Is_Empty (Container.Base.all));

      function Key (Container : Map; Position : Cursor) return Key_Type is
        (Hashed_Maps.Key (Container.Base.all, Position.Outer));

      function Element
        (Container : Map; Position : Cursor) return Element_Type is
        (Hashed_Maps.Element (Container.Base.all, Position.Outer));

      procedure Replace_Element
        (Container : in out Map; Position : Cursor; New_Item : Element_Type) is
      begin
         Hashed_Maps.Replace_Element
           (Container.Base.all, Position.Outer, New_Item);
      end Replace_Element;

      procedure Query_Element
        (Container : Map; Position : Cursor;
         Process : not null access procedure
           (Key : Key_Type; Element : Element_Type)) is
      begin
         Hashed_Maps.Query_Element
           (Container.Base.all, Position.Outer, Process);
      end Query_Element;

      procedure Update_Element
        (Container : in out Map; Position : Cursor;
         Process : not null access procedure
           (Key : Key_Type; Element : in out Element_Type)) is
      begin
         Hashed_Maps.Update_Element
           (Container.Base.all, Position.Outer, Process);
      end Update_Element;

      procedure Replace
        (Container : in out Map; Key : Key_Type; New_Item : Element_Type) is
      begin
         Hashed_Maps.Replace (Container.Base.all, Key, New_Item);
      end Replace;

      function First (Container : Map) return Cursor is
        (Outer => Hashed_Maps.First (Container.Base.all));

      function Next (Container : Map; Position : Cursor) return Cursor is
        (Outer => Hashed_Maps.Next (Container.Base.all, Position.Outer));

      procedure Next (Container : Map; Position : in out Cursor) is
      begin
         Hashed_Maps.Next (Container.Base.all, Position.Outer);
      end Next;

      function Find (Container : Map; Key : Key_Type) return Cursor is
        (Outer => Hashed_Maps.Find (Container.Base.all, Key));

      function Element (Container : Map; Key : Key_Type) return Element_Type is
        (Hashed_Maps.Element (Container.Base.all, Key));

      function Contains (Container : Map; Key : Key_Type) return Boolean is
        (Hashed_Maps.Contains (Container.Base.all, Key));

      procedure Iterate
        (Container : Map;
         Process : not null access procedure (Position : Cursor)) is

         procedure Visit (Position : Hashed_Maps.Cursor) is
         begin
            Process ((Outer => Position));
         end Visit;
      begin
         Hashed_Maps.Iterate (Container.Base.all, Visit'Access);
      end Iterate;

      function Iterate (Container : Map)
        return Map_Iterator_Interfaces.Parallel_Iterator'Class
      is
      begin
         return Result : Iterator do
            Result.Inner.Data := Container.Base.Data;
         end return;
      end Iterate;

   end Stable;

   --  End of the text written by make_stable_containers.py

end Ada.Containers.Hashed_Maps;
