with Ada.Unchecked_Deallocation;

package body Ada.Containers.Vectors is

   procedure Free is new
     Ada.Unchecked_Deallocation (Element_Type, Element_Access);
   procedure Free is new
     Ada.Unchecked_Deallocation (Element_Array, Array_Access);
   procedure Free is new
     Ada.Unchecked_Deallocation (Vector_Data, Data_Access);

   function Size_Of (Container : Vector) return Natural is
     (if Container.Data = null then 0 else Container.Data.Last);

   function To_Position (Index : Extended_Index) return Integer is
     (Integer (Index) - Integer (Index_Type'First) + 1);
   --  Return the position in Data.Items

   function To_Index_Of (N : Natural) return Extended_Index is
     (Extended_Index (Integer (Index_Type'First) + N - 1));

   function Checked_Position
     (Container : Vector; Index : Extended_Index) return Positive is
      N : constant Integer := To_Position (Index);
   begin
      if N not in 1 .. Size_Of (Container) then
         raise Constraint_Error with "Index is out of range";
      end if;
      return N;
   end Checked_Position;

   procedure Check_Cursor (Position : Cursor) is
   begin
      if Position.Data = null then
         raise Constraint_Error with "Position cursor has no element";
      elsif Position.N not in 1 .. Position.Data.Last then
         raise Constraint_Error with "Position cursor is out of range";
      end if;
   end Check_Cursor;

   procedure Check_Cursor (Container : Vector; Position : Cursor) is
   begin
      if Position.Data = null then
         raise Constraint_Error with "Position cursor has no element";
      elsif Position.Data /= Container.Data then
         raise Program_Error with
           "Position cursor denotes wrong container";
      end if;
      Check_Cursor (Position);
   end Check_Cursor;

   ---------------
   -- Tampering --
   ---------------

   function Is_Definite return Boolean is (Element_Type'Definite);

   function Tampering_With_Cursors_Prohibited
     (Container : Vector) return Boolean is
     (Container.Data /= null
      and then Tampering.Cursors_Prohibited (Container.Data.Counts));

   function Tampering_With_Elements_Prohibited
     (Container : Vector) return Boolean is
     (not Is_Definite and then Container.Data /= null
      and then Tampering.Elements_Prohibited (Container.Data.Counts));

   procedure Check_Cursors (Container : Vector) is
   begin
      if Container.Data /= null then
         Tampering.Check_Cursors (Container.Data.Counts);
      end if;
   end Check_Cursors;

   procedure Check_Elements (Container : Vector) is
   begin
      if Container.Data /= null and then not Is_Definite then
         Tampering.Check_Elements (Container.Data.Counts);
      end if;
   end Check_Elements;

   function Has_References (Container : Vector) return Boolean is
     (Tampering.Elements_Prohibited (Container.Data.Counts));
   --  Return True if there might be a reference to an element, so that the
   --  elements, which are then of a definite type, have to stay in place

   type Constant_Access is access constant Vector;
   type Variable_Access is access all Vector;
   function To_Variable (Ptr : Constant_Access) return Variable_Access
     with Import, External_Name => "#same_word";

   function Data_Of (Container : Vector) return Data_Access is
   --  Return the data, for an iterator.  An empty vector might not have it
   --  yet.
   begin
      if Container.Data = null then
         To_Variable (Container'Unchecked_Access).Data := new Vector_Data;
      end if;
      return Container.Data;
   end Data_Of;

   procedure Check_Room (Container : Vector; Size : Natural) is
   --  Raise an exception if the vector cannot have Size elements
   begin
      if Size > 0
        and then Integer (Index_Type'First)
                   > Integer (Index_Type'Last) - (Size - 1)
      then
         raise Constraint_Error with "Too many elements for Index_Type";
      end if;
   end Check_Room;

   procedure Grow (Container : in out Vector; Size : Natural) is
   --  Make room for at least Size elements
      New_Size : Natural := Size;
      New_Items : Array_Access;
   begin
      Check_Room (Container, Size);
      if Container.Data = null then
         Container.Data := new Vector_Data;
      end if;
      if Size <= Container.Data.Size then
         return;
      end if;
      if New_Size < 2 * Container.Data.Size then
         New_Size := 2 * Container.Data.Size;
      end if;
      New_Items := new Element_Array'(1 .. New_Size => null);
      for I in 1 .. Container.Data.Last loop
         New_Items (I) := Container.Data.Items (I);
      end loop;
      if Container.Data.Items /= null then
         Free (Container.Data.Items);
      end if;
      Container.Data.Items := New_Items;
      Container.Data.Size := New_Size;
   end Grow;

   procedure Open_Gap
     (Container : in out Vector; Before : Positive; Count : Natural) is
   --  Make room for Count elements at position Before
   begin
      Grow (Container, Container.Size_Of + Count);
      for I in reverse Before .. Container.Data.Last loop
         Container.Data.Items (I + Count) := Container.Data.Items (I);
      end loop;
      Container.Data.Last := Container.Data.Last + Count;
   end Open_Gap;

   function Position_Before
     (Container : Vector; Before : Extended_Index) return Positive is
      N : constant Integer := To_Position (Before);
   begin
      if N not in 1 .. Size_Of (Container) + 1 then
         raise Constraint_Error with "Before index is out of range";
      end if;
      return N;
   end Position_Before;

   function Position_Before
     (Container : Vector; Before : Cursor) return Positive is
   begin
      if Before.Data = null then
         return Size_Of (Container) + 1;
      elsif Before.Data /= Container.Data then
         raise Program_Error with "Before cursor denotes wrong container";
      end if;
      return (if Before.N > Size_Of (Container) then Size_Of (Container) + 1
              else Before.N);
   end Position_Before;

   procedure Insert_At
     (Container : in out Vector; N : Positive; New_Item : Element_Type;
      Count : Count_Type) is
   begin
      if Count > 0 then
         Open_Gap (Container, N, Natural (Count));
         for I in N .. N + Natural (Count) - 1 loop
            Container.Data.Items (I) := new Element_Type'(New_Item);
         end loop;
      end if;
   end Insert_At;

   procedure Insert_At
     (Container : in out Vector; N : Positive; New_Item : Vector) is
      Source : constant Vector := New_Item;
      --  A copy, in case it is Container
      Count  : constant Natural := Size_Of (Source);
   begin
      if Count > 0 then
         Open_Gap (Container, N, Count);
         for I in 1 .. Count loop
            Container.Data.Items (N + I - 1) :=
              new Element_Type'(Source.Data.Items (I).all);
         end loop;
      end if;
   end Insert_At;

   procedure Delete_At
     (Container : in out Vector; N : Positive; Count : Count_Type) is
      Last : Natural;
      Num  : Natural;
   begin
      if Container.Data = null or else Count = 0 then
         return;
      end if;
      Last := Container.Data.Last;
      Num := (if Count_Type (Last - N + 1) < Count then Last - N + 1
              else Natural (Count));
      for I in N .. N + Num - 1 loop
         Free (Container.Data.Items (I));
      end loop;
      for I in N + Num .. Last loop
         Container.Data.Items (I - Num) := Container.Data.Items (I);
      end loop;
      for I in Last - Num + 1 .. Last loop
         Container.Data.Items (I) := null;
      end loop;
      Container.Data.Last := Last - Num;
   end Delete_At;

   ----------------
   -- Life cycle --
   ----------------

   procedure Adjust (Container : in out Vector) is
      Source : constant Data_Access := Container.Data;
   begin
      Container.Data := null;
      if Source /= null and then Source.Last > 0 then
         Grow (Container, Source.Last);
         for I in 1 .. Source.Last loop
            Container.Data.Items (I) :=
              new Element_Type'(Source.Items (I).all);
         end loop;
         Container.Data.Last := Source.Last;
      end if;
   end Adjust;

   procedure Finalize (Container : in out Vector) is
   begin
      --  If this fails, everything has to remain for the iterator
      Check_Cursors (Container);
      if Container.Data /= null then
         for I in 1 .. Container.Data.Last loop
            Free (Container.Data.Items (I));
         end loop;
         if Container.Data.Items /= null then
            Free (Container.Data.Items);
         end if;
         Free (Container.Data);
      end if;
   end Finalize;

   function Empty_Vector return Vector is
   begin
      return Result : Vector;
   end Empty_Vector;

   function Empty (Capacity : Count_Type := 0) return Vector is
   begin
      return Result : Vector do
         if Capacity > 0 then
            Reserve_Capacity (Result, Capacity);
         end if;
      end return;
   end Empty;

   function "=" (Left, Right : Vector) return Boolean is
   begin
      if Size_Of (Left) /= Size_Of (Right) then
         return False;
      end if;
      for I in 1 .. Size_Of (Left) loop
         if not (Left.Data.Items (I).all = Right.Data.Items (I).all) then
            return False;
         end if;
      end loop;
      return True;
   end "=";

   function To_Vector (Length : Count_Type) return Vector is
   begin
      return Result : Vector := Empty (Length) do
         Set_Length (Result, Length);
      end return;
   end To_Vector;

   function To_Vector
     (New_Item : Element_Type; Length : Count_Type) return Vector is
   begin
      return Result : Vector := Empty (Length) do
         Insert_At (Result, 1, New_Item, Length);
      end return;
   end To_Vector;

   function New_Vector (First, Last : Index_Type) return Vector is
     (To_Vector
        (Count_Type
           (Integer'Max
              (0, Index_Type'Pos (Last) - Index_Type'Pos (First) + 1))));

   function "&" (Left, Right : Vector) return Vector is
   begin
      return Result : Vector := Empty (Length (Left) + Length (Right)) do
         Append (Result, Left);
         Append (Result, Right);
      end return;
   end "&";

   function "&" (Left : Vector; Right : Element_Type) return Vector is
   begin
      return Result : Vector := Empty (Length (Left) + 1) do
         Append (Result, Left);
         Append (Result, Right);
      end return;
   end "&";

   function "&" (Left : Element_Type; Right : Vector) return Vector is
   begin
      return Result : Vector := Empty (Length (Right) + 1) do
         Append (Result, Left);
         Append (Result, Right);
      end return;
   end "&";

   function "&" (Left, Right : Element_Type) return Vector is
   begin
      return Result : Vector := Empty (2) do
         Append (Result, Left);
         Append (Result, Right);
      end return;
   end "&";

   procedure Assign (Target : in out Vector; Source : Vector) is
   begin
      Check_Cursors (Target);
      if Target.Data /= Source.Data or else Target.Data = null then
         Target := Source;
      end if;
   end Assign;

   function Copy
     (Source : Vector; Capacity : Count_Type := 0) return Vector is
   begin
      if Capacity /= 0 and then Capacity < Length (Source) then
         raise Capacity_Error with
           "Requested capacity is less than Source length";
      end if;
      return Result : Vector :=
        Empty (Count_Type'Max (Capacity, Length (Source)))
      do
         Append (Result, Source);
      end return;
   end Copy;

   procedure Move (Target : in out Vector; Source : in out Vector) is
   begin
      Check_Cursors (Target);
      Check_Cursors (Source);
      if Target.Data /= Source.Data then
         Finalize (Target);
         Target.Data := Source.Data;
         Source.Data := null;
      end if;
   end Move;

   ----------
   -- Size --
   ----------

   function Capacity (Container : Vector) return Count_Type is
     (if Container.Data = null then 0
      else Count_Type (Container.Data.Size));

   procedure Reserve_Capacity
     (Container : in out Vector; Capacity : Count_Type) is
   begin
      Check_Cursors (Container);
      if Capacity > 0 then
         Grow (Container, Natural (Capacity));
      end if;
   end Reserve_Capacity;

   function Length (Container : Vector) return Count_Type is
     (Count_Type (Size_Of (Container)));

   procedure Set_Length (Container : in out Vector; Length : Count_Type) is
      Old : constant Natural := Size_Of (Container);
   begin
      Check_Cursors (Container);
      if Natural (Length) < Old then
         Delete_At (Container, Natural (Length) + 1, Count_Type (Old));
      elsif Natural (Length) > Old then
         Grow (Container, Natural (Length));
         for I in Old + 1 .. Natural (Length) loop
            Container.Data.Items (I) := new Element_Type;
         end loop;
         Container.Data.Last := Natural (Length);
      end if;
   end Set_Length;

   function Is_Empty (Container : Vector) return Boolean is
     (Size_Of (Container) = 0);

   procedure Clear (Container : in out Vector) is
   begin
      Check_Cursors (Container);
      if Container.Data /= null then
         Delete_At (Container, 1, Count_Type (Container.Data.Last));
      end if;
   end Clear;

   --------------
   -- Elements --
   --------------

   function Has_Element (Position : Cursor) return Boolean is
     (Position.Data /= null and then Position.N in 1 .. Position.Data.Last);

   function To_Cursor
     (Container : Vector; Index : Extended_Index) return Cursor is
     (if To_Position (Index) in 1 .. Size_Of (Container)
      then (Container.Data, To_Position (Index)) else No_Element);

   function To_Index (Position : Cursor) return Extended_Index is
     (if Has_Element (Position) then To_Index_Of (Position.N) else No_Index);

   function Element
     (Container : Vector; Index : Index_Type) return Element_Type is
     (Container.Data.Items (Checked_Position (Container, Index)).all);

   function Element (Position : Cursor) return Element_Type is
   begin
      Check_Cursor (Position);
      return Position.Data.Items (Position.N).all;
   end Element;

   procedure Replace_At
     (Container : in out Vector; N : Positive; New_Item : Element_Type) is
      Old : Element_Access := Container.Data.Items (N);
   begin
      if Has_References (Container) then
         Old.all := New_Item;
         return;
      end if;
      Container.Data.Items (N) := new Element_Type'(New_Item);
      Free (Old);
   end Replace_At;

   procedure Replace_Element
     (Container : in out Vector; Index : Index_Type;
      New_Item : Element_Type) is
   begin
      Check_Elements (Container);
      Replace_At (Container, Checked_Position (Container, Index), New_Item);
   end Replace_Element;

   procedure Replace_Element
     (Container : in out Vector; Position : Cursor;
      New_Item : Element_Type) is
   begin
      Check_Elements (Container);
      Check_Cursor (Container, Position);
      Replace_At (Container, Position.N, New_Item);
   end Replace_Element;

   procedure Query_Element
     (Container : Vector; Index : Index_Type;
      Process : not null access procedure (Element : Element_Type)) is
      N    : constant Positive := Checked_Position (Container, Index);
      Mark : Tampering.Mark;
   begin
      Mark.Start (Container.Data.Counts'Access, With_Elements => True);
      Process (Container.Data.Items (N).all);
   end Query_Element;

   procedure Query_Element
     (Position : Cursor;
      Process : not null access procedure (Element : Element_Type)) is
      Mark : Tampering.Mark;
   begin
      Check_Cursor (Position);
      Mark.Start (Position.Data.Counts'Access, With_Elements => True);
      Process (Position.Data.Items (Position.N).all);
   end Query_Element;

   procedure Update_Element
     (Container : in out Vector; Index : Index_Type;
      Process : not null access procedure (Element : in out Element_Type)) is
      N    : constant Positive := Checked_Position (Container, Index);
      Mark : Tampering.Mark;
   begin
      Mark.Start (Container.Data.Counts'Access, With_Elements => True);
      Process (Container.Data.Items (N).all);
   end Update_Element;

   procedure Update_Element
     (Container : in out Vector; Position : Cursor;
      Process : not null access procedure (Element : in out Element_Type)) is
      Mark : Tampering.Mark;
   begin
      Check_Cursor (Container, Position);
      Mark.Start (Container.Data.Counts'Access, With_Elements => True);
      Process (Container.Data.Items (Position.N).all);
   end Update_Element;

   function Constant_Reference
     (Container : Vector; Index : Index_Type)
      return Constant_Reference_Type is
   begin
      return Result : Constant_Reference_Type do
         Result.Element := Container.Data.Items
           (Checked_Position (Container, Index));
         Result.Mark.Start (Container.Data.Counts'Access);
      end return;
   end Constant_Reference;

   function Reference
     (Container : in out Vector; Index : Index_Type)
      return Reference_Type is
   begin
      return Result : Reference_Type do
         Result.Element := Container.Data.Items
           (Checked_Position (Container, Index));
         Result.Mark.Start (Container.Data.Counts'Access);
      end return;
   end Reference;

   function Constant_Reference
     (Container : Vector; Position : Cursor)
      return Constant_Reference_Type is
   begin
      Check_Cursor (Container, Position);
      return Result : Constant_Reference_Type do
         Result.Element := Position.Data.Items (Position.N);
         Result.Mark.Start (Position.Data.Counts'Access);
      end return;
   end Constant_Reference;

   function Reference
     (Container : in out Vector; Position : Cursor)
      return Reference_Type is
   begin
      Check_Cursor (Container, Position);
      return Result : Reference_Type do
         Result.Element := Position.Data.Items (Position.N);
         Result.Mark.Start (Position.Data.Counts'Access);
      end return;
   end Reference;

   --------------------------
   -- Insertion, deletion --
   --------------------------

   procedure Insert
     (Container : in out Vector; Before : Extended_Index;
      New_Item : Vector) is
   begin
      Check_Cursors (Container);
      Insert_At (Container, Position_Before (Container, Before), New_Item);
   end Insert;

   procedure Insert
     (Container : in out Vector; Before : Cursor; New_Item : Vector) is
   begin
      Check_Cursors (Container);
      Insert_At (Container, Position_Before (Container, Before), New_Item);
   end Insert;

   procedure Insert
     (Container : in out Vector; Before : Cursor; New_Item : Vector;
      Position : out Cursor) is
      N : Positive;
   begin
      Check_Cursors (Container);
      N := Position_Before (Container, Before);
      Insert_At (Container, N, New_Item);
      Position := (Container.Data, N);
   end Insert;

   procedure Insert
     (Container : in out Vector; Before : Extended_Index;
      New_Item : Element_Type; Count : Count_Type := 1) is
   begin
      Check_Cursors (Container);
      Insert_At
        (Container, Position_Before (Container, Before), New_Item, Count);
   end Insert;

   procedure Insert
     (Container : in out Vector; Before : Cursor;
      New_Item : Element_Type; Count : Count_Type := 1) is
   begin
      Check_Cursors (Container);
      Insert_At
        (Container, Position_Before (Container, Before), New_Item, Count);
   end Insert;

   procedure Insert
     (Container : in out Vector; Before : Cursor; New_Item : Element_Type;
      Position : out Cursor; Count : Count_Type := 1) is
      N : Positive;
   begin
      Check_Cursors (Container);
      N := Position_Before (Container, Before);
      Insert_At (Container, N, New_Item, Count);
      Position := (Container.Data, N);
   end Insert;

   procedure Insert_Space_At
     (Container : in out Vector; N : Positive; Count : Count_Type) is
   begin
      if Count > 0 then
         Open_Gap (Container, N, Natural (Count));
         for I in N .. N + Natural (Count) - 1 loop
            Container.Data.Items (I) := new Element_Type;
         end loop;
      end if;
   end Insert_Space_At;

   procedure Insert
     (Container : in out Vector; Before : Extended_Index;
      Count : Count_Type := 1) is
   begin
      Insert_Space (Container, Before, Count);
   end Insert;

   procedure Insert
     (Container : in out Vector; Before : Cursor;
      Position : out Cursor; Count : Count_Type := 1) is
   begin
      Insert_Space (Container, Before, Position, Count);
   end Insert;

   procedure Insert_Space
     (Container : in out Vector; Before : Extended_Index;
      Count : Count_Type := 1) is
   begin
      Check_Cursors (Container);
      Insert_Space_At (Container, Position_Before (Container, Before), Count);
   end Insert_Space;

   procedure Insert_Space
     (Container : in out Vector; Before : Cursor;
      Position : out Cursor; Count : Count_Type := 1) is
      N : Positive;
   begin
      Check_Cursors (Container);
      N := Position_Before (Container, Before);
      Insert_Space_At (Container, N, Count);
      Position := (Container.Data, N);
   end Insert_Space;

   procedure Prepend (Container : in out Vector; New_Item : Vector) is
   begin
      Check_Cursors (Container);
      Insert_At (Container, 1, New_Item);
   end Prepend;

   procedure Prepend
     (Container : in out Vector; New_Item : Element_Type;
      Count : Count_Type := 1) is
   begin
      Check_Cursors (Container);
      Insert_At (Container, 1, New_Item, Count);
   end Prepend;

   procedure Append (Container : in out Vector; New_Item : Vector) is
   begin
      Check_Cursors (Container);
      Insert_At (Container, Size_Of (Container) + 1, New_Item);
   end Append;

   procedure Append (Container : in out Vector; New_Item : Element_Type) is
   begin
      Append (Container, New_Item, 1);
   end Append;

   procedure Append
     (Container : in out Vector; New_Item : Element_Type;
      Count : Count_Type) is
   begin
      Check_Cursors (Container);
      Insert_At (Container, Size_Of (Container) + 1, New_Item, Count);
   end Append;

   procedure Insert_Vector
     (Container : in out Vector; Before : Extended_Index;
      New_Item : Vector) is
   begin
      Insert (Container, Before, New_Item);
   end Insert_Vector;

   procedure Insert_Vector
     (Container : in out Vector; Before : Cursor; New_Item : Vector) is
   begin
      Insert (Container, Before, New_Item);
   end Insert_Vector;

   procedure Insert_Vector
     (Container : in out Vector; Before : Cursor; New_Item : Vector;
      Position : out Cursor) is
   begin
      Insert (Container, Before, New_Item, Position);
   end Insert_Vector;

   procedure Prepend_Vector (Container : in out Vector; New_Item : Vector) is
   begin
      Check_Cursors (Container);
      Insert_At (Container, 1, New_Item);
   end Prepend_Vector;

   procedure Append_Vector (Container : in out Vector; New_Item : Vector) is
   begin
      Check_Cursors (Container);
      Insert_At (Container, Size_Of (Container) + 1, New_Item);
   end Append_Vector;

   procedure Delete
     (Container : in out Vector; Index : Extended_Index;
      Count : Count_Type := 1) is
      N : constant Integer := To_Position (Index);
   begin
      Check_Cursors (Container);
      if N not in 1 .. Size_Of (Container) + 1 then
         raise Constraint_Error with "Index is out of range";
      end if;
      Delete_At (Container, N, Count);
   end Delete;

   procedure Delete
     (Container : in out Vector; Position : in out Cursor;
      Count : Count_Type := 1) is
   begin
      Check_Cursors (Container);
      Check_Cursor (Container, Position);
      Delete_At (Container, Position.N, Count);
      Position := No_Element;
   end Delete;

   procedure Delete_First
     (Container : in out Vector; Count : Count_Type := 1) is
   begin
      Check_Cursors (Container);
      Delete_At (Container, 1, Count);
   end Delete_First;

   procedure Delete_Last
     (Container : in out Vector; Count : Count_Type := 1) is
      Old : constant Natural := Size_Of (Container);
   begin
      Check_Cursors (Container);
      if Count >= Count_Type (Old) then
         Clear (Container);
      else
         Delete_At (Container, Old - Natural (Count) + 1, Count);
      end if;
   end Delete_Last;

   procedure Swap_At (Container : in out Vector; I, J : Positive) is
      Old : constant Element_Access := Container.Data.Items (I);
   begin
      if Has_References (Container) then
         declare
            Copy : constant Element_Type := Old.all;
         begin
            Old.all := Container.Data.Items (J).all;
            Container.Data.Items (J).all := Copy;
         end;
         return;
      end if;
      Container.Data.Items (I) := Container.Data.Items (J);
      Container.Data.Items (J) := Old;
   end Swap_At;

   procedure Reverse_Elements (Container : in out Vector) is
      Last : constant Natural := Size_Of (Container);
   begin
      Check_Elements (Container);
      for I in 1 .. Last / 2 loop
         Swap_At (Container, I, Last + 1 - I);
      end loop;
   end Reverse_Elements;

   procedure Swap (Container : in out Vector; I, J : Index_Type) is
   begin
      Check_Elements (Container);
      Swap_At (Container, Checked_Position (Container, I),
               Checked_Position (Container, J));
   end Swap;

   procedure Swap (Container : in out Vector; I, J : Cursor) is
   begin
      Check_Elements (Container);
      Check_Cursor (Container, I);
      Check_Cursor (Container, J);
      Swap_At (Container, I.N, J.N);
   end Swap;

   --------------------------
   -- First, Last, search --
   --------------------------

   function First_Index (Container : Vector) return Index_Type is
     (Index_Type'First);

   function First (Container : Vector) return Cursor is
     (if Size_Of (Container) = 0 then No_Element else (Container.Data, 1));

   function First_Element (Container : Vector) return Element_Type is
     (Element (Container, Index_Type'First));

   function Last_Index (Container : Vector) return Extended_Index is
     (To_Index_Of (Size_Of (Container)));

   function Last (Container : Vector) return Cursor is
     (if Size_Of (Container) = 0 then No_Element
      else (Container.Data, Container.Data.Last));

   function Last_Element (Container : Vector) return Element_Type is
   begin
      if Size_Of (Container) = 0 then
         raise Constraint_Error with "Container is empty";
      end if;
      return Container.Data.Items (Container.Data.Last).all;
   end Last_Element;

   function Next (Position : Cursor) return Cursor is
     (if Has_Element (Position) and then Position.N < Position.Data.Last
      then (Position.Data, Position.N + 1) else No_Element);

   procedure Next (Position : in out Cursor) is
   begin
      Position := Next (Position);
   end Next;

   function Previous (Position : Cursor) return Cursor is
     (if Has_Element (Position) and then Position.N > 1
      then (Position.Data, Position.N - 1) else No_Element);

   procedure Previous (Position : in out Cursor) is
   begin
      Position := Previous (Position);
   end Previous;

   function Search
     (Container : Vector; Item : Element_Type; From : Positive)
      return Natural is
   --  Return the position of Item, or zero
   begin
      for I in From .. Size_Of (Container) loop
         if Container.Data.Items (I).all = Item then
            return I;
         end if;
      end loop;
      return 0;
   end Search;

   function Reverse_Search
     (Container : Vector; Item : Element_Type; From : Natural)
      return Natural is
   begin
      for I in reverse 1 .. From loop
         if Container.Data.Items (I).all = Item then
            return I;
         end if;
      end loop;
      return 0;
   end Reverse_Search;

   function Find_Index
     (Container : Vector; Item : Element_Type;
      Index : Index_Type := Index_Type'First) return Extended_Index is
     (To_Index_Of (Search (Container, Item, To_Position (Index))));

   function Find
     (Container : Vector; Item : Element_Type;
      Position : Cursor := No_Element) return Cursor is
      N : Natural;
   begin
      if Position.Data /= null then
         Check_Cursor (Container, Position);
      end if;
      N := Search
        (Container, Item, (if Position.Data = null then 1 else Position.N));
      return (if N = 0 then No_Element else (Container.Data, N));
   end Find;

   function Reverse_Find_Index
     (Container : Vector; Item : Element_Type;
      Index : Index_Type := Index_Type'Last) return Extended_Index is
      From : constant Integer :=
        (if Index > Last_Index (Container) then Size_Of (Container)
         else To_Position (Index));
   begin
      return To_Index_Of (Reverse_Search (Container, Item, From));
   end Reverse_Find_Index;

   function Reverse_Find
     (Container : Vector; Item : Element_Type;
      Position : Cursor := No_Element) return Cursor is
      N : Natural;
   begin
      if Position.Data /= null then
         Check_Cursor (Container, Position);
      end if;
      N := Reverse_Search
        (Container, Item,
         (if Position.Data = null then Size_Of (Container)
          else Position.N));
      return (if N = 0 then No_Element else (Container.Data, N));
   end Reverse_Find;

   function Contains
     (Container : Vector; Item : Element_Type) return Boolean is
     (Search (Container, Item, 1) > 0);

   ---------------
   -- Iteration --
   ---------------

   procedure Iterate
     (Container : Vector;
      Process : not null access procedure (Position : Cursor)) is
      Mark : Tampering.Mark;
   begin
      if Size_Of (Container) > 0 then
         Mark.Start (Container.Data.Counts'Access);
      end if;
      for I in 1 .. Size_Of (Container) loop
         Process ((Container.Data, I));
      end loop;
   end Iterate;

   procedure Reverse_Iterate
     (Container : Vector;
      Process : not null access procedure (Position : Cursor)) is
      Mark : Tampering.Mark;
   begin
      if Size_Of (Container) > 0 then
         Mark.Start (Container.Data.Counts'Access);
      end if;
      for I in reverse 1 .. Size_Of (Container) loop
         Process ((Container.Data, I));
      end loop;
   end Reverse_Iterate;

   function Iterate (Container : Vector)
     return Vector_Iterator_Interfaces.Parallel_Reversible_Iterator'Class is
   begin
      return Result : Iterator do
         Result.Data := Data_Of (Container);
         Result.Mark.Start (Result.Data.Counts'Access);
      end return;
   end Iterate;

   function Iterate (Container : Vector; Start : Cursor)
     return Vector_Iterator_Interfaces.Reversible_Iterator'Class is
   begin
      Check_Cursor (Container, Start);
      return Result : Iterator do
         Result.Data := Container.Data;
         Result.Start := Start.N;
         Result.Mark.Start (Result.Data.Counts'Access);
      end return;
   end Iterate;

   function First (Object : Iterator) return Cursor is
     (if Object.Data = null or else Object.Data.Last = 0 then No_Element
      elsif Object.Start > 0 then (Object.Data, Object.Start)
      else (Object.Data, 1));

   function Last (Object : Iterator) return Cursor is
     (if Object.Data = null or else Object.Data.Last = 0 then No_Element
      elsif Object.Start > 0 then (Object.Data, Object.Start)
      else (Object.Data, Object.Data.Last));

   function Next (Object : Iterator; Position : Cursor) return Cursor is
     (Next (Position));

   function Previous (Object : Iterator; Position : Cursor) return Cursor is
     (Previous (Position));

   procedure Split_Into_Chunks
     (Object     : in out Iterator;
      Max_Chunks : in     Vector_Iterator_Interfaces.Chunk_Index)
   is
      Length : constant Natural :=
        (if Object.Data = null then 0
         elsif Object.Start > 0 then Object.Data.Last - Object.Start + 1
         else Object.Data.Last);
      Count  : constant Positive :=
        Natural'Max (1, Natural'Min (Length, Max_Chunks));
   begin
      Chunked.Check_Is_Split (Object, False);
      Object.Chunks.Firsts := new Chunked.Cursor_Array (1 .. Count);
      if Length > 0 then
         for I in 1 .. Count loop
            Object.Chunks.Firsts (I) :=
              (Object.Data,
               Natural'Max (1, Object.Start)
               + Chunked.Chunk_Start (I - 1, Count, Length));
         end loop;
      end if;
   end Split_Into_Chunks;

   -------------
   -- Sorting --
   -------------

   package body Generic_Sorting is

      function Is_Sorted (Container : Vector) return Boolean is
      begin
         for I in 2 .. Size_Of (Container) loop
            if Container.Data.Items (I).all < Container.Data.Items (I - 1).all
            then
               return False;
            end if;
         end loop;
         return True;
      end Is_Sorted;

      procedure Sort (Container : in out Vector) is
      --  Merge sort, from the bottom up
         Last : constant Natural := Size_Of (Container);
         Width : Positive := 1;
         From, To : Array_Access;
         Places   : Array_Access;
         Low, Middle, High, Left, Right : Natural;
      begin
         Check_Elements (Container);
         if Last < 2 then
            return;
         elsif Has_References (Container) then
            Places := new Element_Array'(Container.Data.Items.all);
         end if;
         From := new Element_Array'(1 .. Last => null);
         To := Container.Data.Items;
         while Width < Last loop
            for I in 1 .. Last loop
               From (I) := To (I);
            end loop;
            Low := 1;
            while Low <= Last loop
               Middle := Integer'Min (Low + Width, Last + 1);
               High := Integer'Min (Low + 2 * Width, Last + 1);
               Left := Low;
               Right := Middle;
               for I in Low .. High - 1 loop
                  if Left < Middle
                    and then (Right >= High
                              or else not (From (Right).all < From (Left).all))
                  then
                     To (I) := From (Left);
                     Left := Left + 1;
                  else
                     To (I) := From (Right);
                     Right := Right + 1;
                  end if;
               end loop;
               Low := High;
            end loop;
            Width := 2 * Width;
         end loop;
         if Places /= null then
            --  Give each place its new value, rather than another element
            for I in 1 .. Last loop
               From (I) := new Element_Type'(To (I).all);
            end loop;
            for I in 1 .. Last loop
               Places (I).all := From (I).all;
               Free (From (I));
               To (I) := Places (I);
            end loop;
            Free (Places);
         end if;
         Free (From);
      end Sort;

      procedure Merge (Target : in out Vector; Source : in out Vector) is
      begin
         Check_Cursors (Target);
         Check_Cursors (Source);
         if Target.Data = Source.Data then
            if Target.Data = null then
               return;
            end if;
            raise Program_Error with
              "Target and Source denote same non-empty container";
         end if;
         Append (Target, Source);
         Clear (Source);
         Sort (Target);
      end Merge;

   end Generic_Sorting;

   --  These have the container as a parameter as well

   function Has_Element
     (Container : Vector; Position : Cursor) return Boolean is
     (Position.Data = Container.Data and then Has_Element (Position));

   procedure Check_Is_Within (Container : Vector; Position : Cursor) is
   --  Check that Position is No_Element or designates an element of Container
   begin
      if Position /= No_Element then
         Check_Cursor (Container, Position);
      end if;
   end Check_Is_Within;

   function Element
     (Container : Vector; Position : Cursor) return Element_Type is
   begin
      Check_Cursor (Container, Position);
      return Element (Position);
   end Element;

   procedure Query_Element
     (Container : Vector; Position : Cursor;
      Process : not null access procedure (Element : Element_Type)) is
   begin
      Check_Cursor (Container, Position);
      Query_Element (Position, Process);
   end Query_Element;

   function To_Index
     (Container : Vector; Position : Cursor) return Extended_Index is
   begin
      Check_Is_Within (Container, Position);
      return To_Index (Position);
   end To_Index;

   function Next (Container : Vector; Position : Cursor) return Cursor is
   begin
      Check_Is_Within (Container, Position);
      return Next (Position);
   end Next;

   procedure Next (Container : Vector; Position : in out Cursor) is
   begin
      Position := Next (Container, Position);
   end Next;

   function Previous (Container : Vector; Position : Cursor) return Cursor is
   begin
      Check_Is_Within (Container, Position);
      return Previous (Position);
   end Previous;

   procedure Previous (Container : Vector; Position : in out Cursor) is
   begin
      Position := Previous (Container, Position);
   end Previous;

   procedure Put_Image
     (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      Arg    : in Vector)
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
         Extended_Index'Put_Image (Buffer, To_Index (Position));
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
      Item   : in out Vector; Count : Count_Type)
   is
   begin
      for I in 1 .. Count loop
         Append (Item, Element_Type'Input (Stream));
      end loop;
   end Add_Items;

   procedure Read_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Vector)
   is
      Count : Count_Type;
   begin
      Clear (Item);
      Count_Type'Read (Stream, Count);
      Add_Items (Stream, Item, Count);
   end Read_Items;

   procedure Write_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in Vector)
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
        Ada.Unchecked_Deallocation (Vectors.Vector, Owned_Access);

      overriding procedure Initialize (Container : in out Vector) is
      begin
         Container.Mark.Start
           (Data_Of (Container.Base.all).Counts'Access, With_Elements => True);
      end Initialize;

      overriding procedure Finalize (Container : in out Vector) is
      begin
         Container.Mark.Stop;
         if Container.Owned /= null then
            Free (Container.Owned);
         end if;
      end Finalize;

      function Copy (Source : Vectors.Vector) return Vector is
         New_Base : constant Owned_Access :=
           new Vectors.Vector'(Source);
      begin
         return Result : Vector (New_Base) do
            Result.Owned := New_Base;
         end return;
      end Copy;

      function Empty_Vector return Vector is
        (Copy (Vectors.Empty_Vector));

      procedure Assign
        (Target : in out Vectors.Vector; Source : Vector) is
      begin
         Vectors.Assign (Target, Source.Base.all);
      end Assign;

      function No_Element return Cursor is
        (Outer => Vectors.No_Element);

      function Has_Element (Position : Cursor) return Boolean is
        (Vectors.Has_Element (Position.Outer));

      function Has_Element
        (Container : Vector; Position : Cursor) return Boolean is
        (Vectors.Has_Element (Container.Base.all, Position.Outer));

      function Constant_Reference
        (Container : Vector; Index : Index_Type)
         return Constant_Reference_Type is
      begin
         return
           (Element =>
              Container.Base.Data.Items
                (Checked_Position (Container.Base.all, Index)));
      end Constant_Reference;

      function Reference
        (Container : in out Vector; Index : Index_Type)
         return Reference_Type is
      begin
         return
           (Element =>
              Container.Base.Data.Items
                (Checked_Position (Container.Base.all, Index)));
      end Reference;

      function Constant_Reference
        (Container : Vector; Position : Cursor)
         return Constant_Reference_Type is
      begin
         Check_Cursor (Container.Base.all, Position.Outer);
         return (Element => Container.Base.Data.Items (Position.Outer.N));
      end Constant_Reference;

      function Reference
        (Container : in out Vector; Position : Cursor)
         return Reference_Type is
      begin
         Check_Cursor (Container.Base.all, Position.Outer);
         return (Element => Container.Base.Data.Items (Position.Outer.N));
      end Reference;

      type Iterator is limited new
        Vector_Iterator_Interfaces.Parallel_Reversible_Iterator with
      record
         Inner : Vectors.Iterator;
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
         Max_Chunks : in     Vector_Iterator_Interfaces.Chunk_Index);
      overriding function Chunk_Count
        (Object : Iterator) return Vector_Iterator_Interfaces.Chunk_Index is
        (Chunk_Count (Object.Inner));
      overriding function First
        (Object : Iterator;
         Chunk  : Vector_Iterator_Interfaces.Chunk_Index) return Cursor is
        (Outer => First (Object.Inner, Chunk));
      overriding function Next
        (Object   : Iterator;
         Position : Cursor;
         Chunk    : Vector_Iterator_Interfaces.Chunk_Index) return Cursor is
        (Outer => Next (Object.Inner, Position.Outer, Chunk));

      overriding procedure Split_Into_Chunks
        (Object     : in out Iterator;
         Max_Chunks : in     Vector_Iterator_Interfaces.Chunk_Index) is
      begin
         Split_Into_Chunks (Object.Inner, Max_Chunks);
      end Split_Into_Chunks;

      function "=" (Left, Right : Vector) return Boolean is
        (Vectors."=" (Left.Base.all, Right.Base.all));

      function Empty (Capacity : Count_Type := 0) return Vector is
        (Copy (Vectors.Empty (Capacity)));

      function To_Vector (Length : Count_Type) return Vector is
        (Copy (Vectors.To_Vector (Length)));

      function To_Vector
        (New_Item : Element_Type; Length : Count_Type) return Vector is
        (Copy (Vectors.To_Vector (New_Item, Length)));

      function New_Vector (First, Last : Index_Type) return Vector is
        (Copy (Vectors.New_Vector (First, Last)));

      function "&" (Left, Right : Vector) return Vector is
        (Copy (Vectors."&" (Left.Base.all, Right.Base.all)));

      function "&" (Left : Vector; Right : Element_Type) return Vector is
        (Copy (Vectors."&" (Left.Base.all, Right)));

      function "&" (Left : Element_Type; Right : Vector) return Vector is
        (Copy (Vectors."&" (Left, Right.Base.all)));

      function "&" (Left, Right : Element_Type) return Vector is
        (Copy (Vectors."&" (Left, Right)));

      function Capacity (Container : Vector) return Count_Type is
        (Vectors.Capacity (Container.Base.all));

      function Length (Container : Vector) return Count_Type is
        (Vectors.Length (Container.Base.all));

      function Is_Empty (Container : Vector) return Boolean is
        (Vectors.Is_Empty (Container.Base.all));

      function To_Cursor
        (Container : Vector; Index : Extended_Index) return Cursor is
        (Outer => Vectors.To_Cursor (Container.Base.all, Index));

      function To_Index
        (Container : Vector; Position : Cursor) return Extended_Index is
        (Vectors.To_Index (Container.Base.all, Position.Outer));

      function Element
        (Container : Vector; Index : Index_Type) return Element_Type is
        (Vectors.Element (Container.Base.all, Index));

      function Element
        (Container : Vector; Position : Cursor) return Element_Type is
        (Vectors.Element (Container.Base.all, Position.Outer));

      procedure Replace_Element
        (Container : in out Vector; Index : Index_Type;
         New_Item : Element_Type) is
      begin
         Vectors.Replace_Element (Container.Base.all, Index, New_Item);
      end Replace_Element;

      procedure Replace_Element
        (Container : in out Vector; Position : Cursor;
         New_Item : Element_Type) is
      begin
         Vectors.Replace_Element
           (Container.Base.all, Position.Outer, New_Item);
      end Replace_Element;

      procedure Query_Element
        (Container : Vector; Index : Index_Type;
         Process : not null access procedure (Element : Element_Type)) is
      begin
         Vectors.Query_Element (Container.Base.all, Index, Process);
      end Query_Element;

      procedure Query_Element
        (Container : Vector; Position : Cursor;
         Process : not null access procedure (Element : Element_Type)) is
      begin
         Vectors.Query_Element (Container.Base.all, Position.Outer, Process);
      end Query_Element;

      procedure Update_Element
        (Container : in out Vector; Index : Index_Type;
         Process : not null access procedure
           (Element : in out Element_Type)) is
      begin
         Vectors.Update_Element (Container.Base.all, Index, Process);
      end Update_Element;

      procedure Update_Element
        (Container : in out Vector; Position : Cursor;
         Process : not null access procedure
           (Element : in out Element_Type)) is
      begin
         Vectors.Update_Element (Container.Base.all, Position.Outer, Process);
      end Update_Element;

      procedure Reverse_Elements (Container : in out Vector) is
      begin
         Vectors.Reverse_Elements (Container.Base.all);
      end Reverse_Elements;

      procedure Swap (Container : in out Vector; I, J : Index_Type) is
      begin
         Vectors.Swap (Container.Base.all, I, J);
      end Swap;

      procedure Swap (Container : in out Vector; I, J : Cursor) is
      begin
         Vectors.Swap (Container.Base.all, I.Outer, J.Outer);
      end Swap;

      function First_Index (Container : Vector) return Index_Type is
        (Vectors.First_Index (Container.Base.all));

      function First (Container : Vector) return Cursor is
        (Outer => Vectors.First (Container.Base.all));

      function First_Element (Container : Vector) return Element_Type is
        (Vectors.First_Element (Container.Base.all));

      function Last_Index (Container : Vector) return Extended_Index is
        (Vectors.Last_Index (Container.Base.all));

      function Last (Container : Vector) return Cursor is
        (Outer => Vectors.Last (Container.Base.all));

      function Last_Element (Container : Vector) return Element_Type is
        (Vectors.Last_Element (Container.Base.all));

      function Next (Container : Vector; Position : Cursor) return Cursor is
        (Outer => Vectors.Next (Container.Base.all, Position.Outer));

      procedure Next (Container : Vector; Position : in out Cursor) is
      begin
         Vectors.Next (Container.Base.all, Position.Outer);
      end Next;

      function Previous (Container : Vector;
      Position : Cursor) return Cursor is
        (Outer => Vectors.Previous (Container.Base.all, Position.Outer));

      procedure Previous (Container : Vector; Position : in out Cursor) is
      begin
         Vectors.Previous (Container.Base.all, Position.Outer);
      end Previous;

      function Find_Index
        (Container : Vector; Item : Element_Type;
         Index : Index_Type := Index_Type'First) return Extended_Index is
        (Vectors.Find_Index (Container.Base.all, Item, Index));

      function Find
        (Container : Vector; Item : Element_Type;
         Position : Cursor := No_Element) return Cursor is
        (Outer => Vectors.Find (Container.Base.all, Item, Position.Outer));

      function Reverse_Find_Index
        (Container : Vector; Item : Element_Type;
         Index : Index_Type := Index_Type'Last) return Extended_Index is
        (Vectors.Reverse_Find_Index (Container.Base.all, Item, Index));

      function Reverse_Find
        (Container : Vector; Item : Element_Type;
         Position : Cursor := No_Element) return Cursor is
        (Outer => Vectors.Reverse_Find
           (Container.Base.all, Item, Position.Outer));

      function Contains
        (Container : Vector; Item : Element_Type) return Boolean is
        (Vectors.Contains (Container.Base.all, Item));

      procedure Iterate
        (Container : Vector;
         Process : not null access procedure (Position : Cursor)) is

         procedure Visit (Position : Vectors.Cursor) is
         begin
            Process ((Outer => Position));
         end Visit;
      begin
         Vectors.Iterate (Container.Base.all, Visit'Access);
      end Iterate;

      procedure Reverse_Iterate
        (Container : Vector;
         Process : not null access procedure (Position : Cursor)) is

         procedure Visit (Position : Vectors.Cursor) is
         begin
            Process ((Outer => Position));
         end Visit;
      begin
         Vectors.Reverse_Iterate (Container.Base.all, Visit'Access);
      end Reverse_Iterate;

      function Iterate (Container : Vector)
        return Vector_Iterator_Interfaces.Parallel_Reversible_Iterator'Class
      is
      begin
         return Result : Iterator do
            Result.Inner.Data := Container.Base.Data;
         end return;
      end Iterate;

      function Iterate (Container : Vector; Start : Cursor)
        return Vector_Iterator_Interfaces.Reversible_Iterator'Class
      is
      begin
         Check_Cursor (Container.Base.all, Start.Outer);
         return Result : Iterator do
            Result.Inner.Data := Container.Base.Data;
            Result.Inner.Start := Start.Outer.N;
         end return;
      end Iterate;

      package body Generic_Sorting is

         package Outer_Sorting is new Vectors.Generic_Sorting ("<");

         function Is_Sorted (Container : Vector) return Boolean is
           (Outer_Sorting.Is_Sorted (Container.Base.all));

         procedure Sort (Container : in out Vector) is
         begin
            Outer_Sorting.Sort (Container.Base.all);
         end Sort;

      end Generic_Sorting;

   end Stable;

   --  End of the text written by make_stable_containers.py

end Ada.Containers.Vectors;
