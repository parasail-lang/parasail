--  Ada.Containers.Vectors (RM A.18.2)
--
--  Element_Type can be indefinite, so that Indefinite_Vectors is the same
--  package.  A vector refers to a separate object, which stays where it is
--  while the vector is passed around, so that cursors can refer to it.
--
--  build/make_bounded_containers.py makes the bounded version from this one.

with Ada.Finalization;
with Ada.Containers.Chunked_Iterators;
with Ada.Containers.Tampering;
with Ada.Iterator_Interfaces;
with Ada.Streams;
with Ada.Strings.Text_Buffers;

generic
   type Index_Type is range <>;
   type Element_Type (<>) is private;
   with function "=" (Left, Right : Element_Type) return Boolean is <>;
package Ada.Containers.Vectors
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   subtype Extended_Index is Index_Type'Base
     range Index_Type'Base'Pred (Index_Type'First) .. Index_Type'Last;
   No_Index : constant Extended_Index := Extended_Index'First;

   type Vector is tagged private
     with Constant_Indexing => Constant_Reference,
          Variable_Indexing => Reference,
          Default_Iterator  => Iterate,
          Iterator_Element  => Element_Type,
          Iterator_View     => Stable.Vector,
          Aggregate         => (Empty          => Empty,
                                Add_Unnamed    => Append,
                                New_Indexed    => New_Vector,
                                Assign_Indexed => Replace_Element);

   type Cursor is private;
   No_Element : constant Cursor;

   function Has_Element (Position : Cursor) return Boolean
     with Global => in all, Use_Formal => null;
   function Has_Element (Container : Vector; Position : Cursor) return Boolean
     with Global => null, Use_Formal => null;

   package Vector_Iterator_Interfaces is new
     Ada.Iterator_Interfaces (Cursor, Has_Element);

   overriding function "=" (Left, Right : Vector) return Boolean;

   function Tampering_With_Cursors_Prohibited
     (Container : Vector) return Boolean
     with Global => null, Use_Formal => null;
   function Tampering_With_Elements_Prohibited
     (Container : Vector) return Boolean
     with Global => null, Use_Formal => null;
   --  False if Element_Type is definite, since an element is then replaced
   --  without moving it

   function Empty_Vector return Vector
     with Global => null;
   --  This is a constant in the RM
   function Empty (Capacity : Count_Type := 0) return Vector
     with Global => null;

   function Maximum_Length return Count_Type
     with Global => null, Use_Formal => null;
   function To_Vector (Length : Count_Type) return Vector;
   function To_Vector
     (New_Item : Element_Type; Length : Count_Type) return Vector;
   function New_Vector (First, Last : Index_Type) return Vector
     with Pre => First = Index_Type'First or else raise Constraint_Error;

   function "&" (Left, Right : Vector) return Vector;
   function "&" (Left : Vector; Right : Element_Type) return Vector;
   function "&" (Left : Element_Type; Right : Vector) return Vector;
   function "&" (Left, Right : Element_Type) return Vector;

   function Capacity (Container : Vector) return Count_Type
     with Global => null, Use_Formal => null;
   procedure Reserve_Capacity
     (Container : in out Vector; Capacity : Count_Type);
   function Length (Container : Vector) return Count_Type
     with Global => null, Use_Formal => null;
   procedure Set_Length (Container : in out Vector; Length : Count_Type);
   function Is_Empty (Container : Vector) return Boolean
     with Global => null, Use_Formal => null;
   procedure Clear (Container : in out Vector);

   function To_Cursor
     (Container : Vector; Index : Extended_Index) return Cursor
     with Global => null, Use_Formal => null;
   function To_Index (Position : Cursor) return Extended_Index
     with Global => in all;
   function To_Index
     (Container : Vector; Position : Cursor) return Extended_Index
     with Global => null, Use_Formal => null;

   function Element
     (Container : Vector; Index : Index_Type) return Element_Type
     with Global => null, Use_Formal => Element_Type;
   function Element (Position : Cursor) return Element_Type
     with Global => in all, Use_Formal => Element_Type;
   function Element
     (Container : Vector; Position : Cursor) return Element_Type
     with Global => null, Use_Formal => Element_Type;
   procedure Replace_Element
     (Container : in out Vector; Index : Index_Type; New_Item : Element_Type);
   procedure Replace_Element
     (Container : in out Vector; Position : Cursor; New_Item : Element_Type);

   procedure Query_Element
     (Container : Vector; Index : Index_Type;
      Process : not null access procedure (Element : Element_Type));
   procedure Query_Element
     (Position : Cursor;
      Process : not null access procedure (Element : Element_Type))
     with Global => in all;
   procedure Query_Element
     (Container : Vector; Position : Cursor;
      Process : not null access procedure (Element : Element_Type));
   procedure Update_Element
     (Container : in out Vector; Index : Index_Type;
      Process : not null access procedure (Element : in out Element_Type));
   procedure Update_Element
     (Container : in out Vector; Position : Cursor;
      Process : not null access procedure (Element : in out Element_Type));

   type Element_Access is access all Element_Type;

   --  While a reference exists, tampering with elements is prohibited
   type Constant_Reference_Type is record
      Element : access constant Element_Type;
      Mark    : Tampering.Reference_Mark;
   end record with Implicit_Dereference => Element;
   type Reference_Type is record
      Element : Element_Access;
      Mark    : Tampering.Reference_Mark;
   end record with Implicit_Dereference => Element;

   function Constant_Reference
     (Container : Vector; Index : Index_Type) return Constant_Reference_Type
     with Global => null, Use_Formal => null;
   function Reference
     (Container : in out Vector; Index : Index_Type) return Reference_Type
     with Global => null, Use_Formal => null;
   function Constant_Reference
     (Container : Vector; Position : Cursor) return Constant_Reference_Type
     with Global => null, Use_Formal => null;
   function Reference
     (Container : in out Vector; Position : Cursor) return Reference_Type
     with Global => null, Use_Formal => null;

   procedure Assign (Target : in out Vector; Source : Vector);
   function Copy
     (Source : Vector; Capacity : Count_Type := 0) return Vector;
   procedure Move (Target : in out Vector; Source : in out Vector);

   procedure Insert_Vector
     (Container : in out Vector; Before : Extended_Index; New_Item : Vector);
   procedure Insert_Vector
     (Container : in out Vector; Before : Cursor; New_Item : Vector);
   procedure Insert_Vector
     (Container : in out Vector; Before : Cursor; New_Item : Vector;
      Position : out Cursor);
   procedure Prepend_Vector (Container : in out Vector; New_Item : Vector);
   procedure Append_Vector (Container : in out Vector; New_Item : Vector);

   --  Until Ada 2022 these had the same names as those for elements.  The old
   --  names remain, as in GNAT.
   procedure Insert
     (Container : in out Vector; Before : Extended_Index; New_Item : Vector);
   procedure Insert
     (Container : in out Vector; Before : Cursor; New_Item : Vector);
   procedure Insert
     (Container : in out Vector; Before : Cursor; New_Item : Vector;
      Position : out Cursor);
   procedure Insert
     (Container : in out Vector; Before : Extended_Index;
      New_Item : Element_Type; Count : Count_Type := 1);
   procedure Insert
     (Container : in out Vector; Before : Cursor;
      New_Item : Element_Type; Count : Count_Type := 1);
   procedure Insert
     (Container : in out Vector; Before : Cursor; New_Item : Element_Type;
      Position : out Cursor; Count : Count_Type := 1);
   procedure Insert
     (Container : in out Vector; Before : Extended_Index;
      Count : Count_Type := 1);
   procedure Insert
     (Container : in out Vector; Before : Cursor;
      Position : out Cursor; Count : Count_Type := 1);
   --  These two add elements with the default value.  They are not in
   --  Indefinite_Vectors.

   procedure Insert_Space
     (Container : in out Vector; Before : Extended_Index;
      Count : Count_Type := 1);
   procedure Insert_Space
     (Container : in out Vector; Before : Cursor;
      Position : out Cursor; Count : Count_Type := 1);

   procedure Prepend (Container : in out Vector; New_Item : Vector);
   procedure Prepend
     (Container : in out Vector; New_Item : Element_Type;
      Count : Count_Type := 1);
   procedure Append (Container : in out Vector; New_Item : Vector);
   procedure Append
     (Container : in out Vector; New_Item : Element_Type;
      Count : Count_Type);
   procedure Append (Container : in out Vector; New_Item : Element_Type);

   procedure Delete
     (Container : in out Vector; Index : Extended_Index;
      Count : Count_Type := 1);
   procedure Delete
     (Container : in out Vector; Position : in out Cursor;
      Count : Count_Type := 1);
   procedure Delete_First
     (Container : in out Vector; Count : Count_Type := 1);
   procedure Delete_Last
     (Container : in out Vector; Count : Count_Type := 1);

   procedure Reverse_Elements (Container : in out Vector);
   procedure Swap (Container : in out Vector; I, J : Index_Type);
   procedure Swap (Container : in out Vector; I, J : Cursor);

   function First_Index (Container : Vector) return Index_Type
     with Global => null, Use_Formal => null;
   function First (Container : Vector) return Cursor
     with Global => null, Use_Formal => null;
   function First_Element (Container : Vector) return Element_Type;
   function Last_Index (Container : Vector) return Extended_Index
     with Global => null, Use_Formal => null;
   function Last (Container : Vector) return Cursor
     with Global => null, Use_Formal => null;
   function Last_Element (Container : Vector) return Element_Type;

   function Next (Position : Cursor) return Cursor
     with Global => in all, Use_Formal => null;
   procedure Next (Position : in out Cursor)
     with Global => in all, Use_Formal => null;
   function Next (Container : Vector; Position : Cursor) return Cursor
     with Global => null, Use_Formal => null;
   procedure Next (Container : Vector; Position : in out Cursor)
     with Global => null, Use_Formal => null;
   function Previous (Position : Cursor) return Cursor
     with Global => in all, Use_Formal => null;
   procedure Previous (Position : in out Cursor)
     with Global => in all, Use_Formal => null;
   function Previous (Container : Vector; Position : Cursor) return Cursor
     with Global => null, Use_Formal => null;
   procedure Previous (Container : Vector; Position : in out Cursor)
     with Global => null, Use_Formal => null;

   function Find_Index
     (Container : Vector; Item : Element_Type;
      Index : Index_Type := Index_Type'First) return Extended_Index;
   function Find
     (Container : Vector; Item : Element_Type;
      Position : Cursor := No_Element) return Cursor;
   function Reverse_Find_Index
     (Container : Vector; Item : Element_Type;
      Index : Index_Type := Index_Type'Last) return Extended_Index;
   function Reverse_Find
     (Container : Vector; Item : Element_Type;
      Position : Cursor := No_Element) return Cursor;
   function Contains
     (Container : Vector; Item : Element_Type) return Boolean;

   procedure Iterate
     (Container : Vector;
      Process : not null access procedure (Position : Cursor))
     with Allows_Exit;
   procedure Reverse_Iterate
     (Container : Vector;
      Process : not null access procedure (Position : Cursor))
     with Allows_Exit;
   function Iterate (Container : Vector)
     return Vector_Iterator_Interfaces.Parallel_Reversible_Iterator'Class;
   function Iterate (Container : Vector; Start : Cursor)
     return Vector_Iterator_Interfaces.Reversible_Iterator'Class;

   generic
      with function "<" (Left, Right : Element_Type) return Boolean is <>;
   package Generic_Sorting is
      function Is_Sorted (Container : Vector) return Boolean;
      procedure Sort (Container : in out Vector);
      procedure Merge (Target : in out Vector; Source : in out Vector);
   end Generic_Sorting;

   --  Written by build/make_stable_containers.py; do not edit.

   package Stable is

      type Vector (Base : not null access Vectors.Vector) is
        tagged limited private
        with Constant_Indexing => Constant_Reference,
             Variable_Indexing => Reference,
             Default_Iterator  => Iterate,
             Iterator_Element  => Element_Type;
      --  A view of Base, or the owner of Base.  Either way, tampering with the
      --  elements of Base is prohibited as long as this exists.

      type Cursor is private;
      function No_Element return Cursor
        with Global => null;
      --  This is a constant in the RM

      function Has_Element (Position : Cursor) return Boolean
        with Global => in all, Use_Formal => null;
      function Has_Element
        (Container : Vector; Position : Cursor) return Boolean
        with Global => null, Use_Formal => null;

      package Vector_Iterator_Interfaces is new
        Ada.Iterator_Interfaces (Cursor, Has_Element);

      function Empty_Vector return Vector
        with Global => null;
      --  This is a constant in the RM

      procedure Assign
        (Target : in out Vectors.Vector; Source : Vector);
      function Copy (Source : Vectors.Vector) return Vector;

      type Constant_Reference_Type
        (Element : not null access constant Element_Type) is
        limited private
        with Implicit_Dereference => Element;
      type Reference_Type
        (Element : not null access Element_Type) is
        limited private
        with Implicit_Dereference => Element;

      function Constant_Reference
        (Container : Vector; Index : Index_Type)
         return Constant_Reference_Type
        with Global => null, Use_Formal => null;
      function Reference
        (Container : in out Vector; Index : Index_Type)
         return Reference_Type
        with Global => null, Use_Formal => null;
      function Constant_Reference
        (Container : Vector; Position : Cursor)
         return Constant_Reference_Type
        with Global => null, Use_Formal => null;
      function Reference
        (Container : in out Vector; Position : Cursor)
         return Reference_Type
        with Global => null, Use_Formal => null;

      function "=" (Left, Right : Vector) return Boolean;
      function Empty (Capacity : Count_Type := 0) return Vector
        with Global => null;
      function To_Vector (Length : Count_Type) return Vector;
      function To_Vector
        (New_Item : Element_Type; Length : Count_Type) return Vector;
      function New_Vector (First, Last : Index_Type) return Vector
        with Pre => First = Index_Type'First or else raise Constraint_Error;
      function "&" (Left, Right : Vector) return Vector;
      function "&" (Left : Vector; Right : Element_Type) return Vector;
      function "&" (Left : Element_Type; Right : Vector) return Vector;
      function "&" (Left, Right : Element_Type) return Vector;
      function Capacity (Container : Vector) return Count_Type
        with Global => null, Use_Formal => null;
      function Length (Container : Vector) return Count_Type
        with Global => null, Use_Formal => null;
      function Is_Empty (Container : Vector) return Boolean
        with Global => null, Use_Formal => null;
      function To_Cursor
        (Container : Vector; Index : Extended_Index) return Cursor
        with Global => null, Use_Formal => null;
      function To_Index
        (Container : Vector; Position : Cursor) return Extended_Index
        with Global => null, Use_Formal => null;
      function Element
        (Container : Vector; Index : Index_Type) return Element_Type
        with Global => null, Use_Formal => Element_Type;
      function Element
        (Container : Vector; Position : Cursor) return Element_Type
        with Global => null, Use_Formal => Element_Type;
      procedure Replace_Element
        (Container : in out Vector; Index : Index_Type;
         New_Item : Element_Type);
      procedure Replace_Element
        (Container : in out Vector; Position : Cursor;
         New_Item : Element_Type);
      procedure Query_Element
        (Container : Vector; Index : Index_Type;
         Process : not null access procedure (Element : Element_Type));
      procedure Query_Element
        (Container : Vector; Position : Cursor;
         Process : not null access procedure (Element : Element_Type));
      procedure Update_Element
        (Container : in out Vector; Index : Index_Type;
         Process : not null access procedure (Element : in out Element_Type));
      procedure Update_Element
        (Container : in out Vector; Position : Cursor;
         Process : not null access procedure (Element : in out Element_Type));
      procedure Reverse_Elements (Container : in out Vector);
      procedure Swap (Container : in out Vector; I, J : Index_Type);
      procedure Swap (Container : in out Vector; I, J : Cursor);
      function First_Index (Container : Vector) return Index_Type
        with Global => null, Use_Formal => null;
      function First (Container : Vector) return Cursor
        with Global => null, Use_Formal => null;
      function First_Element (Container : Vector) return Element_Type;
      function Last_Index (Container : Vector) return Extended_Index
        with Global => null, Use_Formal => null;
      function Last (Container : Vector) return Cursor
        with Global => null, Use_Formal => null;
      function Last_Element (Container : Vector) return Element_Type;
      function Next (Container : Vector; Position : Cursor) return Cursor
        with Global => null, Use_Formal => null;
      procedure Next (Container : Vector; Position : in out Cursor)
        with Global => null, Use_Formal => null;
      function Previous (Container : Vector; Position : Cursor) return Cursor
        with Global => null, Use_Formal => null;
      procedure Previous (Container : Vector; Position : in out Cursor)
        with Global => null, Use_Formal => null;
      function Find_Index
        (Container : Vector; Item : Element_Type;
         Index : Index_Type := Index_Type'First) return Extended_Index;
      function Find
        (Container : Vector; Item : Element_Type;
         Position : Cursor := No_Element) return Cursor;
      function Reverse_Find_Index
        (Container : Vector; Item : Element_Type;
         Index : Index_Type := Index_Type'Last) return Extended_Index;
      function Reverse_Find
        (Container : Vector; Item : Element_Type;
         Position : Cursor := No_Element) return Cursor;
      function Contains
        (Container : Vector; Item : Element_Type) return Boolean;
      procedure Iterate
        (Container : Vector;
         Process : not null access procedure (Position : Cursor))
        with Allows_Exit;
      procedure Reverse_Iterate
        (Container : Vector;
         Process : not null access procedure (Position : Cursor))
        with Allows_Exit;
      function Iterate (Container : Vector)
        return Vector_Iterator_Interfaces.Parallel_Reversible_Iterator'Class;
      function Iterate (Container : Vector; Start : Cursor)
        return Vector_Iterator_Interfaces.Reversible_Iterator'Class;

      generic
         with function "<" (Left, Right : Element_Type) return Boolean is <>;
      package Generic_Sorting is
         function Is_Sorted (Container : Vector) return Boolean;
         procedure Sort (Container : in out Vector);
      end Generic_Sorting;

   private

      type Owned_Access is access all Vectors.Vector;

      type Vector (Base : not null access Vectors.Vector) is
        new Ada.Finalization.Limited_Controlled with
      record
         Owned : Owned_Access;  --  Null for a view
         Mark  : Tampering.Mark;
      end record;
      overriding procedure Initialize (Container : in out Vector);
      overriding procedure Finalize (Container : in out Vector);

      type Cursor is record
         Outer : Vectors.Cursor;
      end record;

      type Constant_Reference_Type
        (Element : not null access constant Element_Type) is
        limited null record;
      type Reference_Type
        (Element : not null access Element_Type) is
        limited null record;

   end Stable;

   --  End of the text written by make_stable_containers.py

private

   type Element_Array is array (Positive range <>) of Element_Access;
   type Array_Access is access Element_Array;

   type Vector_Data is limited record
      Items  : Array_Access;
      Size   : Natural := 0;  --  Length of Items.all
      Last   : Natural := 0;  --  Number of elements
      Counts : aliased Tampering.Tamper_Counts;
   end record;
   type Data_Access is access Vector_Data;

   type Vector is new Ada.Finalization.Controlled with record
      Data : Data_Access;  --  Can be null for an empty vector
   end record
     with Put_Image => Put_Image, Read => Read_Items, Write => Write_Items;
   procedure Read_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Vector);
   procedure Write_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in Vector);
   procedure Put_Image
     (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      Arg    : in Vector);
   overriding procedure Adjust (Container : in out Vector);
   overriding procedure Finalize (Container : in out Vector);

   type Cursor is record
      Data : Data_Access;
      N    : Natural := 0;  --  Position in Data.Items
   end record
     with Read => Read_Cursor, Write => Write_Cursor;
   procedure Read_Cursor
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Cursor);
   procedure Write_Cursor
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in Cursor);
   --  These raise Program_Error
   No_Element : constant Cursor := (Data => null, N => 0);

   package Chunked is new Ada.Containers.Chunked_Iterators
     (Cursor, Vector_Iterator_Interfaces);

   type Iterator is new Chunked.Splitter
     and Vector_Iterator_Interfaces.Parallel_Reversible_Iterator with
   record
      Data  : Data_Access;
      Start : Natural := 0;  --  Zero means the whole vector
   end record;
   overriding function First (Object : Iterator) return Cursor;
   overriding function Last (Object : Iterator) return Cursor;
   overriding function Next
     (Object : Iterator; Position : Cursor) return Cursor;
   overriding function Previous
     (Object : Iterator; Position : Cursor) return Cursor;
   overriding procedure Split_Into_Chunks
     (Object     : in out Iterator;
      Max_Chunks : in     Vector_Iterator_Interfaces.Chunk_Index);

end Ada.Containers.Vectors;
