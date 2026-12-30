--  Ada.Containers.Doubly_Linked_Lists (RM A.18.3)
--
--  Element_Type can be indefinite, so that Indefinite_Doubly_Linked_Lists is
--  the same package.  As for vectors, a list refers to a separate object,
--  which cursors refer to as well.
--
--  build/make_bounded_containers.py makes the bounded version from this one.

with Ada.Finalization;
with Ada.Containers.Chunked_Iterators;
with Ada.Containers.Tampering;
with Ada.Iterator_Interfaces;
with Ada.Streams;
with Ada.Strings.Text_Buffers;

generic
   type Element_Type (<>) is private;
   with function "=" (Left, Right : Element_Type) return Boolean is <>;
package Ada.Containers.Doubly_Linked_Lists
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   type List is tagged private
     with Constant_Indexing => Constant_Reference,
          Variable_Indexing => Reference,
          Default_Iterator  => Iterate,
          Iterator_Element  => Element_Type,
          Iterator_View     => Stable.List,
          Aggregate         => (Empty       => Empty,
                                Add_Unnamed => Append);

   type Cursor is private;
   No_Element : constant Cursor;

   function Has_Element (Position : Cursor) return Boolean
     with Global => in all, Use_Formal => null;
   function Has_Element (Container : List; Position : Cursor) return Boolean
     with Global => null, Use_Formal => null;

   package List_Iterator_Interfaces is new
     Ada.Iterator_Interfaces (Cursor, Has_Element);

   overriding function "=" (Left, Right : List) return Boolean;

   function Tampering_With_Cursors_Prohibited
     (Container : List) return Boolean
     with Global => null, Use_Formal => null;
   function Tampering_With_Elements_Prohibited
     (Container : List) return Boolean
     with Global => null, Use_Formal => null;
   --  False if Element_Type is definite, since an element is then replaced
   --  without moving it

   function Empty_List return List
     with Global => null;
   --  This is a constant in the RM
   function Empty return List
     with Global => null;

   function Length (Container : List) return Count_Type
     with Global => null, Use_Formal => null;
   function Is_Empty (Container : List) return Boolean
     with Global => null, Use_Formal => null;
   procedure Clear (Container : in out List);

   function Element (Position : Cursor) return Element_Type
     with Global => in all, Use_Formal => Element_Type;
   function Element
     (Container : List; Position : Cursor) return Element_Type
     with Global => null, Use_Formal => Element_Type;
   procedure Replace_Element
     (Container : in out List; Position : Cursor; New_Item : Element_Type);
   procedure Query_Element
     (Position : Cursor;
      Process : not null access procedure (Element : Element_Type))
     with Global => in all;
   procedure Query_Element
     (Container : List; Position : Cursor;
      Process : not null access procedure (Element : Element_Type));
   procedure Update_Element
     (Container : in out List; Position : Cursor;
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
     (Container : List; Position : Cursor) return Constant_Reference_Type
     with Global => null, Use_Formal => null;
   function Reference
     (Container : in out List; Position : Cursor) return Reference_Type
     with Global => null, Use_Formal => null;

   procedure Assign (Target : in out List; Source : List);
   function Copy (Source : List) return List;
   procedure Move (Target : in out List; Source : in out List);

   procedure Insert
     (Container : in out List; Before : Cursor; New_Item : Element_Type;
      Count : Count_Type := 1);
   procedure Insert
     (Container : in out List; Before : Cursor; New_Item : Element_Type;
      Position : out Cursor; Count : Count_Type := 1);
   procedure Insert
     (Container : in out List; Before : Cursor;
      Position : out Cursor; Count : Count_Type := 1);
   --  Add elements with the default value.  This is not in
   --  Indefinite_Doubly_Linked_Lists.

   procedure Prepend
     (Container : in out List; New_Item : Element_Type;
      Count : Count_Type := 1);
   procedure Append
     (Container : in out List; New_Item : Element_Type;
      Count : Count_Type);
   procedure Append (Container : in out List; New_Item : Element_Type);

   procedure Delete
     (Container : in out List; Position : in out Cursor;
      Count : Count_Type := 1);
   procedure Delete_First
     (Container : in out List; Count : Count_Type := 1);
   procedure Delete_Last
     (Container : in out List; Count : Count_Type := 1);

   procedure Reverse_Elements (Container : in out List);
   procedure Swap (Container : in out List; I, J : Cursor);
   procedure Swap_Links (Container : in out List; I, J : Cursor);

   procedure Splice
     (Target : in out List; Before : Cursor; Source : in out List);
   procedure Splice
     (Target : in out List; Before : Cursor; Source : in out List;
      Position : in out Cursor);
   procedure Splice
     (Container : in out List; Before : Cursor; Position : Cursor);

   function First (Container : List) return Cursor
     with Global => null, Use_Formal => null;
   function First_Element (Container : List) return Element_Type;
   function Last (Container : List) return Cursor
     with Global => null, Use_Formal => null;
   function Last_Element (Container : List) return Element_Type;
   function Next (Position : Cursor) return Cursor
     with Global => in all, Use_Formal => null;
   function Previous (Position : Cursor) return Cursor
     with Global => in all, Use_Formal => null;
   procedure Next (Position : in out Cursor)
     with Global => in all, Use_Formal => null;
   function Next (Container : List; Position : Cursor) return Cursor
     with Global => null, Use_Formal => null;
   procedure Next (Container : List; Position : in out Cursor)
     with Global => null, Use_Formal => null;
   procedure Previous (Position : in out Cursor)
     with Global => in all, Use_Formal => null;
   function Previous (Container : List; Position : Cursor) return Cursor
     with Global => null, Use_Formal => null;
   procedure Previous (Container : List; Position : in out Cursor)
     with Global => null, Use_Formal => null;

   function Find
     (Container : List; Item : Element_Type; Position : Cursor := No_Element)
      return Cursor;
   function Reverse_Find
     (Container : List; Item : Element_Type; Position : Cursor := No_Element)
      return Cursor;
   function Contains (Container : List; Item : Element_Type) return Boolean;

   procedure Iterate
     (Container : List;
      Process : not null access procedure (Position : Cursor))
     with Allows_Exit;
   procedure Reverse_Iterate
     (Container : List;
      Process : not null access procedure (Position : Cursor))
     with Allows_Exit;

   function Iterate (Container : List)
     return List_Iterator_Interfaces.Parallel_Reversible_Iterator'Class;
   function Iterate (Container : List; Start : Cursor)
     return List_Iterator_Interfaces.Reversible_Iterator'Class;

   generic
      with function "<" (Left, Right : Element_Type) return Boolean is <>;
   package Generic_Sorting is
      function Is_Sorted (Container : List) return Boolean;
      procedure Sort (Container : in out List);
      procedure Merge (Target : in out List; Source : in out List);
   end Generic_Sorting;

   --  Written by build/make_stable_containers.py; do not edit.

   package Stable is

      type List (Base : not null access Doubly_Linked_Lists.List) is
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
        (Container : List; Position : Cursor) return Boolean
        with Global => null, Use_Formal => null;

      package List_Iterator_Interfaces is new
        Ada.Iterator_Interfaces (Cursor, Has_Element);

      function Empty_List return List
        with Global => null;
      --  This is a constant in the RM

      procedure Assign
        (Target : in out Doubly_Linked_Lists.List; Source : List);
      function Copy (Source : Doubly_Linked_Lists.List) return List;

      type Constant_Reference_Type
        (Element : not null access constant Element_Type) is
        limited private
        with Implicit_Dereference => Element;
      type Reference_Type
        (Element : not null access Element_Type) is
        limited private
        with Implicit_Dereference => Element;

      function Constant_Reference
        (Container : List; Position : Cursor)
         return Constant_Reference_Type
        with Global => null, Use_Formal => null;
      function Reference
        (Container : in out List; Position : Cursor)
         return Reference_Type
        with Global => null, Use_Formal => null;

      function "=" (Left, Right : List) return Boolean;
      function Empty return List
        with Global => null;
      function Length (Container : List) return Count_Type
        with Global => null, Use_Formal => null;
      function Is_Empty (Container : List) return Boolean
        with Global => null, Use_Formal => null;
      function Element
        (Container : List; Position : Cursor) return Element_Type
        with Global => null, Use_Formal => Element_Type;
      procedure Replace_Element
        (Container : in out List; Position : Cursor; New_Item : Element_Type);
      procedure Query_Element
        (Container : List; Position : Cursor;
         Process : not null access procedure (Element : Element_Type));
      procedure Update_Element
        (Container : in out List; Position : Cursor;
         Process : not null access procedure (Element : in out Element_Type));
      procedure Swap (Container : in out List; I, J : Cursor);
      function First (Container : List) return Cursor
        with Global => null, Use_Formal => null;
      function First_Element (Container : List) return Element_Type;
      function Last (Container : List) return Cursor
        with Global => null, Use_Formal => null;
      function Last_Element (Container : List) return Element_Type;
      function Next (Container : List; Position : Cursor) return Cursor
        with Global => null, Use_Formal => null;
      procedure Next (Container : List; Position : in out Cursor)
        with Global => null, Use_Formal => null;
      function Previous (Container : List; Position : Cursor) return Cursor
        with Global => null, Use_Formal => null;
      procedure Previous (Container : List; Position : in out Cursor)
        with Global => null, Use_Formal => null;
      function Find
        (Container : List; Item : Element_Type;
         Position : Cursor := No_Element)
         return Cursor;
      function Reverse_Find
        (Container : List; Item : Element_Type;
         Position : Cursor := No_Element)
         return Cursor;
      function Contains (Container : List; Item : Element_Type) return Boolean;
      procedure Iterate
        (Container : List;
         Process : not null access procedure (Position : Cursor))
        with Allows_Exit;
      procedure Reverse_Iterate
        (Container : List;
         Process : not null access procedure (Position : Cursor))
        with Allows_Exit;
      function Iterate (Container : List)
        return List_Iterator_Interfaces.Parallel_Reversible_Iterator'Class;
      function Iterate (Container : List; Start : Cursor)
        return List_Iterator_Interfaces.Reversible_Iterator'Class;

   private

      type Owned_Access is access all Doubly_Linked_Lists.List;

      type List (Base : not null access Doubly_Linked_Lists.List) is
        new Ada.Finalization.Limited_Controlled with
      record
         Owned : Owned_Access;  --  Null for a view
         Mark  : Tampering.Mark;
      end record;
      overriding procedure Initialize (Container : in out List);
      overriding procedure Finalize (Container : in out List);

      type Cursor is record
         Outer : Doubly_Linked_Lists.Cursor;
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

   type Node;
   type Node_Access is access Node;
   type Node is record
      Item       : Element_Access;
      Next, Prev : Node_Access;
      Is_Deleted : Boolean := False;
   end record;

   type List_Data is limited record
      First, Last : Node_Access;
      Length      : Count_Type := 0;
      Counts      : aliased Tampering.Tamper_Counts;
   end record;
   type Data_Access is access List_Data;

   type List is new Ada.Finalization.Controlled with record
      Data : Data_Access;  --  Can be null for an empty list
   end record
     with Put_Image => Put_Image, Read => Read_Items, Write => Write_Items;
   procedure Read_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out List);
   procedure Write_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in List);
   procedure Put_Image
     (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      Arg    : in List);
   overriding procedure Adjust (Container : in out List);
   overriding procedure Finalize (Container : in out List);

   type Cursor is record
      Data : Data_Access;
      Ptr  : Node_Access;
   end record
     with Read => Read_Cursor, Write => Write_Cursor;
   procedure Read_Cursor
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Cursor);
   procedure Write_Cursor
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in Cursor);
   --  These raise Program_Error
   No_Element : constant Cursor := (Data => null, Ptr => null);

   package Chunked is new Ada.Containers.Chunked_Iterators
     (Cursor, List_Iterator_Interfaces);

   type Iterator is new Chunked.Splitter
     and List_Iterator_Interfaces.Parallel_Reversible_Iterator with
   record
      Data  : Data_Access;
      Start : Node_Access;  --  Null means the whole list
   end record;
   overriding function First (Object : Iterator) return Cursor;
   overriding function Last (Object : Iterator) return Cursor;
   overriding function Next
     (Object : Iterator; Position : Cursor) return Cursor;
   overriding function Previous
     (Object : Iterator; Position : Cursor) return Cursor;

end Ada.Containers.Doubly_Linked_Lists;
