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
      Check_Cursor (Container, Position);
      if Implementation.Equivalent (Position.Node.Key.all, New_Item) then
         Set_Element (Position.Node, New_Item);
      elsif Contains (Container, New_Item) then
         raise Program_Error with "attempt to replace existing element";
      else
         --  TBD: The cursor should denote the new element
         Implementation.Delete (Container.Data, Position.Node);
         Insert (Container, New_Item);
      end if;
   end Replace_Element;

   procedure Query_Element
     (Position : Cursor;
      Process : not null access procedure (Element : Element_Type)) is
   begin
      Check_Cursor (Position);
      Process (Position.Node.Key.all);
   end Query_Element;

   function Constant_Reference
     (Container : Set; Position : Cursor) return Constant_Reference_Type is
   begin
      Check_Cursor (Container, Position);
      return (Element => Position.Node.Key);
   end Constant_Reference;

   -------------------------
   -- Insertion, deletion --
   -------------------------

   procedure Insert
     (Container : in out Set; New_Item : Element_Type;
      Position : out Cursor; Inserted : out Boolean) is
      Node : Implementation.Node_Access;
   begin
      Implementation.Insert (Container.Data, New_Item, Node, Inserted);
      Position := To_Cursor (Container.Data, Node);
   end Insert;

   procedure Insert (Container : in out Set; New_Item : Element_Type) is
      Position : Cursor;
      Inserted : Boolean;
   begin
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
      Insert (Container, New_Item, Position, Inserted);
      if not Inserted then
         Set_Element (Position.Node, New_Item);
      end if;
   end Include;

   procedure Replace (Container : in out Set; New_Item : Element_Type) is
   begin
      Set_Element (Find_Key (Container, New_Item), New_Item);
   end Replace;

   procedure Exclude (Container : in out Set; Item : Element_Type) is
      Node : constant Implementation.Node_Access :=
        Implementation.Find (Container.Data, Item);
   begin
      if Node /= null then
         Implementation.Delete (Container.Data, Node);
      end if;
   end Exclude;

   procedure Delete (Container : in out Set; Item : Element_Type) is
   begin
      Implementation.Delete (Container.Data, Find_Key (Container, Item));
   end Delete;

   procedure Delete (Container : in out Set; Position : in out Cursor) is
   begin
      Check_Cursor (Container, Position);
      Implementation.Delete (Container.Data, Position.Node);
      Position := No_Element;
   end Delete;

   procedure Delete_First (Container : in out Set) is
   begin
      if not Is_Empty (Container) then
         Implementation.Delete
           (Container.Data, Implementation.First (Container.Data));
      end if;
   end Delete_First;

   procedure Delete_Last (Container : in out Set) is
   begin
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
      if Target.Data /= Source.Data then
         Keep (Target, Source, If_In_Source => True);
      end if;
   end Intersection;

   procedure Difference (Target : in out Set; Source : Set) is
   begin
      if Target.Data = Source.Data then
         Clear (Target);
      else
         Keep (Target, Source, If_In_Source => False);
      end if;
   end Difference;

   procedure Symmetric_Difference (Target : in out Set; Source : Set) is
      Next : Implementation.Node_Access;
   begin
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
   begin
      while Has_Element (Position) loop
         Process (Position);
         Position := Next (Position);
      end loop;
   end Iterate;

   procedure Reverse_Iterate
     (Container : Set;
      Process : not null access procedure (Position : Cursor)) is
      Position : Cursor := Last (Container);
   begin
      while Has_Element (Position) loop
         Process (Position);
         Position := Previous (Position);
      end loop;
   end Reverse_Iterate;

   function Iterate (Container : Set)
     return Set_Iterator_Interfaces.Parallel_Reversible_Iterator'Class is
   begin
      return Result : Iterator do
         Result.Data := Container.Data;
      end return;
   end Iterate;

   function Iterate (Container : Set; Start : Cursor)
     return Set_Iterator_Interfaces.Reversible_Iterator'Class is
   begin
      Check_Cursor (Container, Start);
      return Result : Iterator do
         Result.Data := Container.Data;
         Result.Start := Start.Node;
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

end Ada.Containers.Ordered_Sets;
