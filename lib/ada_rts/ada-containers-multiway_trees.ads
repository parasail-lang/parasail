--  Ada.Containers.Multiway_Trees (RM A.18.10)
--
--  Element_Type can be indefinite, so that Indefinite_Multiway_Trees is the
--  same package.  As for the other containers, a tree refers to a separate
--  object, which cursors refer to as well.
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
package Ada.Containers.Multiway_Trees
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   type Tree is tagged private
     with Constant_Indexing => Constant_Reference,
          Variable_Indexing => Reference,
          Default_Iterator  => Iterate,
          Iterator_Element  => Element_Type,
          Iterator_View     => Stable.Tree;

   type Cursor is private;
   No_Element : constant Cursor;

   function Has_Element (Position : Cursor) return Boolean
     with Global => in all, Use_Formal => null;
   function Has_Element (Container : Tree; Position : Cursor) return Boolean
     with Global => null, Use_Formal => null;

   package Tree_Iterator_Interfaces is new
     Ada.Iterator_Interfaces (Cursor, Has_Element);

   function Equal_Element (Left, Right : Element_Type) return Boolean
     renames "=";
   function Equal_Subtree
     (Left_Position : Cursor; Right_Position : Cursor) return Boolean;
   overriding function "=" (Left, Right : Tree) return Boolean;

   function Tampering_With_Cursors_Prohibited
     (Container : Tree) return Boolean
     with Global => null, Use_Formal => null;
   function Tampering_With_Elements_Prohibited
     (Container : Tree) return Boolean
     with Global => null, Use_Formal => null;
   --  False if Element_Type is definite, since an element is then replaced
   --  without moving it

   function Empty_Tree return Tree
     with Global => null;
   --  This is a constant in the RM
   function Empty return Tree
     with Global => null;

   function Is_Empty (Container : Tree) return Boolean
     with Global => null, Use_Formal => null;
   function Node_Count (Container : Tree) return Count_Type
     with Global => null, Use_Formal => null;
   function Subtree_Node_Count (Position : Cursor) return Count_Type
     with Global => in all, Use_Formal => null;
   function Subtree_Node_Count
     (Container : Tree; Position : Cursor) return Count_Type
     with Global => null, Use_Formal => null;
   function Depth (Position : Cursor) return Count_Type
     with Global => in all, Use_Formal => null;
   function Depth
     (Container : Tree; Position : Cursor) return Count_Type
     with Global => null, Use_Formal => null;
   function Is_Root (Position : Cursor) return Boolean
     with Global => in all, Use_Formal => null;
   function Is_Root
     (Container : Tree; Position : Cursor) return Boolean
     with Global => null, Use_Formal => null;
   function Is_Leaf (Position : Cursor) return Boolean
     with Global => in all, Use_Formal => null;
   function Is_Leaf
     (Container : Tree; Position : Cursor) return Boolean
     with Global => null, Use_Formal => null;
   function Is_Ancestor_Of
     (Container : Tree; Parent : Cursor; Position : Cursor) return Boolean
     with Global => null, Use_Formal => null;
   function Root (Container : Tree) return Cursor
     with Global => null, Use_Formal => null;
   function Meaningful_For
     (Container : Tree; Position : Cursor) return Boolean is
     (Position = No_Element
      or else Is_Root (Container, Position)
      or else Has_Element (Container, Position))
     with Global => null, Use_Formal => null;
   procedure Clear (Container : in out Tree);

   function Element (Position : Cursor) return Element_Type
     with Global => in all, Use_Formal => Element_Type;
   function Element
     (Container : Tree; Position : Cursor) return Element_Type
     with Global => null, Use_Formal => Element_Type;
   procedure Replace_Element
     (Container : in out Tree; Position : Cursor; New_Item : Element_Type);
   procedure Query_Element
     (Position : Cursor;
      Process : not null access procedure (Element : Element_Type))
     with Global => in all;
   procedure Query_Element
     (Container : Tree; Position : Cursor;
      Process : not null access procedure (Element : Element_Type));
   procedure Update_Element
     (Container : in out Tree; Position : Cursor;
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
     (Container : Tree; Position : Cursor) return Constant_Reference_Type
     with Global => null, Use_Formal => null;
   function Reference
     (Container : in out Tree; Position : Cursor) return Reference_Type
     with Global => null, Use_Formal => null;

   procedure Assign (Target : in out Tree; Source : Tree);
   function Copy (Source : Tree) return Tree;
   procedure Move (Target : in out Tree; Source : in out Tree);

   procedure Delete_Leaf (Container : in out Tree; Position : in out Cursor);
   procedure Delete_Subtree
     (Container : in out Tree; Position : in out Cursor);
   procedure Swap (Container : in out Tree; I, J : Cursor);

   function Find (Container : Tree; Item : Element_Type) return Cursor;
   function Find_In_Subtree
     (Position : Cursor; Item : Element_Type) return Cursor
     with Global => in all;
   function Find_In_Subtree
     (Container : Tree; Position : Cursor; Item : Element_Type)
      return Cursor;
   function Ancestor_Find
     (Position : Cursor; Item : Element_Type) return Cursor
     with Global => in all;
   function Ancestor_Find
     (Container : Tree; Position : Cursor; Item : Element_Type)
      return Cursor;
   function Contains (Container : Tree; Item : Element_Type) return Boolean;

   procedure Iterate
     (Container : Tree;
      Process : not null access procedure (Position : Cursor))
     with Allows_Exit;
   procedure Iterate_Subtree
     (Position : Cursor;
      Process : not null access procedure (Position : Cursor))
     with Allows_Exit,
          Global => in all;
   procedure Iterate_Subtree
     (Container : Tree; Position : Cursor;
      Process : not null access procedure (Position : Cursor))
     with Allows_Exit;

   function Iterate (Container : Tree)
     return Tree_Iterator_Interfaces.Parallel_Iterator'Class;
   function Iterate_Subtree (Position : Cursor)
     return Tree_Iterator_Interfaces.Parallel_Iterator'Class;
   function Iterate_Subtree (Container : Tree; Position : Cursor)
     return Tree_Iterator_Interfaces.Parallel_Iterator'Class;

   function Child_Count (Parent : Cursor) return Count_Type
     with Global => in all, Use_Formal => null;
   function Child_Count
     (Container : Tree; Parent : Cursor) return Count_Type
     with Global => null, Use_Formal => null;
   function Child_Depth (Parent, Child : Cursor) return Count_Type
     with Global => in all, Use_Formal => null;
   function Child_Depth
     (Container : Tree; Parent, Child : Cursor) return Count_Type
     with Global => null, Use_Formal => null;

   procedure Insert_Child
     (Container : in out Tree; Parent : Cursor; Before : Cursor;
      New_Item : Element_Type; Count : Count_Type := 1);
   procedure Insert_Child
     (Container : in out Tree; Parent : Cursor; Before : Cursor;
      New_Item : Element_Type; Position : out Cursor;
      Count : Count_Type := 1);
   procedure Insert_Child
     (Container : in out Tree; Parent : Cursor; Before : Cursor;
      Position : out Cursor; Count : Count_Type := 1);
   --  The elements have the default value.  This is not in the package for
   --  indefinite elements.
   procedure Prepend_Child
     (Container : in out Tree; Parent : Cursor; New_Item : Element_Type;
      Count : Count_Type := 1);
   procedure Append_Child
     (Container : in out Tree; Parent : Cursor; New_Item : Element_Type;
      Count : Count_Type := 1);
   procedure Delete_Children (Container : in out Tree; Parent : Cursor);

   procedure Copy_Subtree
     (Target : in out Tree; Parent : Cursor; Before : Cursor;
      Source : Cursor)
     with Global => in all;
   procedure Copy_Local_Subtree
     (Target : in out Tree; Parent : Cursor; Before : Cursor;
      Source : Cursor);
   procedure Copy_Subtree
     (Target : in out Tree; Parent : Cursor; Before : Cursor;
      Source : Tree; Subtree : Cursor);
   procedure Splice_Subtree
     (Target : in out Tree; Parent : Cursor; Before : Cursor;
      Source : in out Tree; Position : in out Cursor);
   procedure Splice_Subtree
     (Container : in out Tree; Parent : Cursor; Before : Cursor;
      Position : Cursor);
   procedure Splice_Children
     (Target : in out Tree; Target_Parent : Cursor; Before : Cursor;
      Source : in out Tree; Source_Parent : Cursor);
   procedure Splice_Children
     (Container : in out Tree; Target_Parent : Cursor; Before : Cursor;
      Source_Parent : Cursor);

   function Parent (Position : Cursor) return Cursor
     with Global => in all, Use_Formal => null;
   function Parent
     (Container : Tree; Position : Cursor) return Cursor
     with Global => null, Use_Formal => null;
   function First_Child (Parent : Cursor) return Cursor
     with Global => in all, Use_Formal => null;
   function First_Child
     (Container : Tree; Parent : Cursor) return Cursor
     with Global => null, Use_Formal => null;
   function First_Child_Element (Parent : Cursor) return Element_Type
     with Global => in all, Use_Formal => Element_Type;
   function First_Child_Element
     (Container : Tree; Parent : Cursor) return Element_Type
     with Global => null, Use_Formal => Element_Type;
   function Last_Child (Parent : Cursor) return Cursor
     with Global => in all, Use_Formal => null;
   function Last_Child
     (Container : Tree; Parent : Cursor) return Cursor
     with Global => null, Use_Formal => null;
   function Last_Child_Element (Parent : Cursor) return Element_Type
     with Global => in all, Use_Formal => Element_Type;
   function Last_Child_Element
     (Container : Tree; Parent : Cursor) return Element_Type
     with Global => null, Use_Formal => Element_Type;
   function Next_Sibling (Position : Cursor) return Cursor
     with Global => in all, Use_Formal => null;
   function Next_Sibling
     (Container : Tree; Position : Cursor) return Cursor
     with Global => null, Use_Formal => null;
   function Previous_Sibling (Position : Cursor) return Cursor
     with Global => in all, Use_Formal => null;
   function Previous_Sibling
     (Container : Tree; Position : Cursor) return Cursor
     with Global => null, Use_Formal => null;
   procedure Next_Sibling (Position : in out Cursor)
     with Global => in all, Use_Formal => null;
   procedure Next_Sibling
     (Container : Tree; Position : in out Cursor)
     with Global => null, Use_Formal => null;
   procedure Previous_Sibling (Position : in out Cursor)
     with Global => in all, Use_Formal => null;
   procedure Previous_Sibling
     (Container : Tree; Position : in out Cursor)
     with Global => null, Use_Formal => null;

   procedure Iterate_Children
     (Parent : Cursor;
      Process : not null access procedure (Position : Cursor))
     with Allows_Exit,
          Global => in all, Use_Formal => null;
   procedure Iterate_Children
     (Container : Tree; Parent : Cursor;
      Process : not null access procedure (Position : Cursor))
     with Allows_Exit;
   procedure Reverse_Iterate_Children
     (Parent : Cursor;
      Process : not null access procedure (Position : Cursor))
     with Allows_Exit,
          Global => in all, Use_Formal => null;
   procedure Reverse_Iterate_Children
     (Container : Tree; Parent : Cursor;
      Process : not null access procedure (Position : Cursor))
     with Allows_Exit;

   function Iterate_Children (Container : Tree; Parent : Cursor)
     return Tree_Iterator_Interfaces.Parallel_Reversible_Iterator'Class;

   --  Written by build/make_stable_containers.py; do not edit.

   package Stable is

      type Tree (Base : not null access Multiway_Trees.Tree) is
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
        (Container : Tree; Position : Cursor) return Boolean
        with Global => null, Use_Formal => null;

      package Tree_Iterator_Interfaces is new
        Ada.Iterator_Interfaces (Cursor, Has_Element);

      function Empty_Tree return Tree
        with Global => null;
      --  This is a constant in the RM

      procedure Assign
        (Target : in out Multiway_Trees.Tree; Source : Tree);
      function Copy (Source : Multiway_Trees.Tree) return Tree;

      type Constant_Reference_Type
        (Element : not null access constant Element_Type) is
        limited private
        with Implicit_Dereference => Element;
      type Reference_Type
        (Element : not null access Element_Type) is
        limited private
        with Implicit_Dereference => Element;

      function Constant_Reference
        (Container : Tree; Position : Cursor)
         return Constant_Reference_Type
        with Global => null, Use_Formal => null;
      function Reference
        (Container : in out Tree; Position : Cursor)
         return Reference_Type
        with Global => null, Use_Formal => null;

      function "=" (Left, Right : Tree) return Boolean;
      function Empty return Tree
        with Global => null;
      function Is_Empty (Container : Tree) return Boolean
        with Global => null, Use_Formal => null;
      function Node_Count (Container : Tree) return Count_Type
        with Global => null, Use_Formal => null;
      function Subtree_Node_Count
        (Container : Tree; Position : Cursor) return Count_Type
        with Global => null, Use_Formal => null;
      function Depth
        (Container : Tree; Position : Cursor) return Count_Type
        with Global => null, Use_Formal => null;
      function Is_Root
        (Container : Tree; Position : Cursor) return Boolean
        with Global => null, Use_Formal => null;
      function Is_Leaf
        (Container : Tree; Position : Cursor) return Boolean
        with Global => null, Use_Formal => null;
      function Is_Ancestor_Of
        (Container : Tree; Parent : Cursor; Position : Cursor) return Boolean
        with Global => null, Use_Formal => null;
      function Root (Container : Tree) return Cursor
        with Global => null, Use_Formal => null;
      function Meaningful_For
        (Container : Tree; Position : Cursor) return Boolean
        with Global => null, Use_Formal => null;
      function Element
        (Container : Tree; Position : Cursor) return Element_Type
        with Global => null, Use_Formal => Element_Type;
      procedure Replace_Element
        (Container : in out Tree; Position : Cursor; New_Item : Element_Type);
      procedure Query_Element
        (Container : Tree; Position : Cursor;
         Process : not null access procedure (Element : Element_Type));
      procedure Update_Element
        (Container : in out Tree; Position : Cursor;
         Process : not null access procedure (Element : in out Element_Type));
      procedure Swap (Container : in out Tree; I, J : Cursor);
      function Find (Container : Tree; Item : Element_Type) return Cursor;
      function Find_In_Subtree
        (Container : Tree; Position : Cursor; Item : Element_Type)
         return Cursor;
      function Ancestor_Find
        (Container : Tree; Position : Cursor; Item : Element_Type)
         return Cursor;
      function Contains (Container : Tree; Item : Element_Type) return Boolean;
      procedure Iterate
        (Container : Tree;
         Process : not null access procedure (Position : Cursor))
        with Allows_Exit;
      procedure Iterate_Subtree
        (Container : Tree; Position : Cursor;
         Process : not null access procedure (Position : Cursor))
        with Allows_Exit;
      function Iterate (Container : Tree)
        return Tree_Iterator_Interfaces.Parallel_Iterator'Class;
      function Iterate_Subtree (Container : Tree; Position : Cursor)
        return Tree_Iterator_Interfaces.Parallel_Iterator'Class;
      function Child_Count
        (Container : Tree; Parent : Cursor) return Count_Type
        with Global => null, Use_Formal => null;
      function Child_Depth
        (Container : Tree; Parent, Child : Cursor) return Count_Type
        with Global => null, Use_Formal => null;
      function Parent
        (Container : Tree; Position : Cursor) return Cursor
        with Global => null, Use_Formal => null;
      function First_Child
        (Container : Tree; Parent : Cursor) return Cursor
        with Global => null, Use_Formal => null;
      function First_Child_Element
        (Container : Tree; Parent : Cursor) return Element_Type
        with Global => null, Use_Formal => Element_Type;
      function Last_Child
        (Container : Tree; Parent : Cursor) return Cursor
        with Global => null, Use_Formal => null;
      function Last_Child_Element
        (Container : Tree; Parent : Cursor) return Element_Type
        with Global => null, Use_Formal => Element_Type;
      function Next_Sibling
        (Container : Tree; Position : Cursor) return Cursor
        with Global => null, Use_Formal => null;
      function Previous_Sibling
        (Container : Tree; Position : Cursor) return Cursor
        with Global => null, Use_Formal => null;
      procedure Next_Sibling
        (Container : Tree; Position : in out Cursor)
        with Global => null, Use_Formal => null;
      procedure Previous_Sibling
        (Container : Tree; Position : in out Cursor)
        with Global => null, Use_Formal => null;
      procedure Iterate_Children
        (Container : Tree; Parent : Cursor;
         Process : not null access procedure (Position : Cursor))
        with Allows_Exit;
      procedure Reverse_Iterate_Children
        (Container : Tree; Parent : Cursor;
         Process : not null access procedure (Position : Cursor))
        with Allows_Exit;
      function Iterate_Children (Container : Tree; Parent : Cursor)
        return Tree_Iterator_Interfaces.Parallel_Reversible_Iterator'Class;

   private

      type Owned_Access is access all Multiway_Trees.Tree;

      type Tree (Base : not null access Multiway_Trees.Tree) is
        new Ada.Finalization.Limited_Controlled with
      record
         Owned : Owned_Access;  --  Null for a view
         Mark  : Tampering.Mark;
      end record;
      overriding procedure Initialize (Container : in out Tree);
      overriding procedure Finalize (Container : in out Tree);

      type Cursor is record
         Outer : Multiway_Trees.Cursor;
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

   type Tree_Access is access all Tree;
   type Node;
   type Node_Access is access Node;
   type Node is record
      Item        : Element_Access;  --  Null for the root node
      Parent      : Node_Access;     --  Null for the root node
      First, Last : Node_Access;     --  The children
      Next, Prev  : Node_Access;     --  The siblings
      Is_Deleted  : Boolean := False;
      Home        : Tree_Access;
      --  For the root of a tree that was finalized, the tree
   end record;

   type Tree_Data is limited record
      Root   : Node_Access;
      Count  : Count_Type := 0;  --  The number of elements
      Counts : aliased Tampering.Tamper_Counts;
   end record;
   type Data_Access is access Tree_Data;

   type Tree is new Ada.Finalization.Controlled with record
      Data : Data_Access;
   end record
     with Put_Image => Put_Image, Read => Read_Items, Write => Write_Items;
   procedure Read_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Tree);
   procedure Write_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in Tree);
   procedure Put_Image
     (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      Arg    : in Tree);
   overriding procedure Initialize (Container : in out Tree);
   overriding procedure Adjust (Container : in out Tree);
   overriding procedure Finalize (Container : in out Tree);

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
     (Cursor, Tree_Iterator_Interfaces);

   type Subtree_Iterator is new Chunked.Splitter with
   record
      Top : Cursor;
   end record;
   overriding function First (Object : Subtree_Iterator) return Cursor;
   overriding function Next
     (Object : Subtree_Iterator; Position : Cursor) return Cursor;

   type Child_Iterator is new Chunked.Splitter
     and Tree_Iterator_Interfaces.Parallel_Reversible_Iterator with
   record
      Parent : Cursor;
   end record;
   overriding function First (Object : Child_Iterator) return Cursor;
   overriding function Last (Object : Child_Iterator) return Cursor;
   overriding function Next
     (Object : Child_Iterator; Position : Cursor) return Cursor;
   overriding function Previous
     (Object : Child_Iterator; Position : Cursor) return Cursor;

end Ada.Containers.Multiway_Trees;
