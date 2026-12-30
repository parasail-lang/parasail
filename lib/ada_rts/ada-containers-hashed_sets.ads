--  Ada.Containers.Hashed_Sets (RM A.18.8)
--
--  Element_Type can be indefinite, so that Indefinite_Hashed_Sets is the
--  same package.
--
--  build/make_bounded_containers.py makes the bounded version from this one.

with Ada.Containers.Hash_Tables;
with Ada.Finalization;
with Ada.Containers.Chunked_Iterators;
with Ada.Containers.Tampering;
with Ada.Iterator_Interfaces;
with Ada.Streams;
with Ada.Strings.Text_Buffers;

generic
   type Element_Type (<>) is private;
   with function Hash (Element : Element_Type) return Hash_Type;
   with function Equivalent_Elements
     (Left, Right : Element_Type) return Boolean;
   with function "=" (Left, Right : Element_Type) return Boolean is <>;
package Ada.Containers.Hashed_Sets
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   package Implementation is new Ada.Containers.Hash_Tables
     (Element_Type, Boolean, Hash, Equivalent_Elements);
   --  Not part of the RM.  The elements of the set are the keys.

   type Set is tagged private
     with Constant_Indexing => Constant_Reference,
          Default_Iterator  => Iterate,
          Iterator_Element  => Element_Type,
          Iterator_View     => Stable.Set,
          Aggregate         => (Empty       => Empty,
                                Add_Unnamed => Include);

   type Cursor is private;
   No_Element : constant Cursor;

   function Has_Element (Position : Cursor) return Boolean
     with Global => in all, Use_Formal => null;
   function Has_Element (Container : Set; Position : Cursor) return Boolean
     with Global => null, Use_Formal => null;

   package Set_Iterator_Interfaces is new
     Ada.Iterator_Interfaces (Cursor, Has_Element);

   overriding function "=" (Left, Right : Set) return Boolean;
   function Equivalent_Sets (Left, Right : Set) return Boolean;

   function Tampering_With_Cursors_Prohibited
     (Container : Set) return Boolean
     with Global => null, Use_Formal => null;

   function Empty_Set return Set
     with Global => null;
   --  This is a constant in the RM
   function Empty (Capacity : Count_Type := 0) return Set
     with Global => null;
   function To_Set (New_Item : Element_Type) return Set;

   function Capacity (Container : Set) return Count_Type
     with Global => null, Use_Formal => null;
   procedure Reserve_Capacity
     (Container : in out Set; Capacity : Count_Type);
   function Length (Container : Set) return Count_Type
     with Global => null, Use_Formal => null;
   function Is_Empty (Container : Set) return Boolean
     with Global => null, Use_Formal => null;
   procedure Clear (Container : in out Set);

   function Element (Position : Cursor) return Element_Type
     with Global => in all, Use_Formal => Element_Type;
   function Element
     (Container : Set; Position : Cursor) return Element_Type
     with Global => null, Use_Formal => Element_Type;
   procedure Replace_Element
     (Container : in out Set; Position : Cursor; New_Item : Element_Type);
   procedure Query_Element
     (Position : Cursor;
      Process : not null access procedure (Element : Element_Type))
     with Global => in all;
   procedure Query_Element
     (Container : Set; Position : Cursor;
      Process : not null access procedure (Element : Element_Type));

   --  While a reference exists, tampering with elements is prohibited
   type Constant_Reference_Type is record
      Element : access constant Element_Type;
      Mark    : Tampering.Reference_Mark;
   end record with Implicit_Dereference => Element;
   function Constant_Reference
     (Container : Set; Position : Cursor) return Constant_Reference_Type
     with Global => null, Use_Formal => null;

   procedure Assign (Target : in out Set; Source : Set);
   function Copy (Source : Set; Capacity : Count_Type := 0) return Set;
   procedure Move (Target : in out Set; Source : in out Set);

   procedure Insert
     (Container : in out Set; New_Item : Element_Type;
      Position : out Cursor; Inserted : out Boolean);
   procedure Insert (Container : in out Set; New_Item : Element_Type);
   procedure Include (Container : in out Set; New_Item : Element_Type);
   procedure Replace (Container : in out Set; New_Item : Element_Type);
   procedure Exclude (Container : in out Set; Item : Element_Type);
   procedure Delete (Container : in out Set; Item : Element_Type);
   procedure Delete (Container : in out Set; Position : in out Cursor);

   procedure Union (Target : in out Set; Source : Set);
   function Union (Left, Right : Set) return Set;
   function "or" (Left, Right : Set) return Set renames Union;
   procedure Intersection (Target : in out Set; Source : Set);
   function Intersection (Left, Right : Set) return Set;
   function "and" (Left, Right : Set) return Set renames Intersection;
   procedure Difference (Target : in out Set; Source : Set);
   function Difference (Left, Right : Set) return Set;
   function "-" (Left, Right : Set) return Set renames Difference;
   procedure Symmetric_Difference (Target : in out Set; Source : Set);
   function Symmetric_Difference (Left, Right : Set) return Set;
   function "xor" (Left, Right : Set) return Set
     renames Symmetric_Difference;
   function Overlap (Left, Right : Set) return Boolean;
   function Is_Subset (Subset : Set; Of_Set : Set) return Boolean;

   function First (Container : Set) return Cursor
     with Global => null, Use_Formal => null;
   function Next (Position : Cursor) return Cursor
     with Global => in all, Use_Formal => null;
   procedure Next (Position : in out Cursor)
     with Global => in all, Use_Formal => null;
   function Next (Container : Set; Position : Cursor) return Cursor
     with Global => null, Use_Formal => null;
   procedure Next (Container : Set; Position : in out Cursor)
     with Global => null, Use_Formal => null;

   function Find (Container : Set; Item : Element_Type) return Cursor;
   function Contains (Container : Set; Item : Element_Type) return Boolean;

   function Equivalent_Elements (Left, Right : Cursor) return Boolean
     with Global => in all;
   function Equivalent_Elements
     (Left : Cursor; Right : Element_Type) return Boolean
     with Global => in all;
   function Equivalent_Elements
     (Left : Element_Type; Right : Cursor) return Boolean
     with Global => in all;

   procedure Iterate
     (Container : Set;
      Process : not null access procedure (Position : Cursor))
     with Allows_Exit;
   function Iterate (Container : Set)
     return Set_Iterator_Interfaces.Parallel_Iterator'Class;

   generic
      type Key_Type (<>) is private;
      with function Key (Element : Element_Type) return Key_Type;
      with function Hash (Key : Key_Type) return Hash_Type;
      with function Equivalent_Keys
        (Left, Right : Key_Type) return Boolean;
   package Generic_Keys
     with Nonblocking
   is
      --  The RM has Global => null here as well, which 6.1.2 (10/5) allows
      --  only for library packages
      function Key (Position : Cursor) return Key_Type
        with Global => in all;
      function Key (Container : Set; Position : Cursor) return Key_Type;

      function Element
        (Container : Set; Key : Key_Type) return Element_Type;
      procedure Replace
        (Container : in out Set; Key : Key_Type; New_Item : Element_Type);
      procedure Exclude (Container : in out Set; Key : Key_Type);
      procedure Delete (Container : in out Set; Key : Key_Type);
      function Find (Container : Set; Key : Key_Type) return Cursor;
      function Contains (Container : Set; Key : Key_Type) return Boolean;

      procedure Update_Element_Preserving_Key
        (Container : in out Set; Position : Cursor;
         Process : not null access procedure
           (Element : in out Element_Type));

      type Key_Check is limited private;
      --  Checks when it is finalized that the key is still the same

      type Reference_Type is limited record
         Element : Implementation.Key_Access;
         Check   : Key_Check;
         Mark    : Tampering.Reference_Mark;
      end record with Implicit_Dereference => Element;

      function Reference_Preserving_Key
        (Container : in out Set; Position : Cursor) return Reference_Type;
      function Constant_Reference
        (Container : Set; Key : Key_Type) return Constant_Reference_Type;
      function Reference_Preserving_Key
        (Container : in out Set; Key : Key_Type) return Reference_Type;

   private

      type Old_Key is access Key_Type;

      type Key_Check is new Ada.Finalization.Limited_Controlled with record
         Data : Implementation.Table_Access;
         Node : Implementation.Node_Access;
         Key  : Old_Key;  --  Null if there is nothing to check
      end record;
      overriding procedure Finalize (Object : in out Key_Check);

   end Generic_Keys;

   --  Written by build/make_stable_containers.py; do not edit.

   package Stable is

      type Set (Base : not null access Hashed_Sets.Set) is
        tagged limited private
        with Constant_Indexing => Constant_Reference,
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
        (Container : Set; Position : Cursor) return Boolean
        with Global => null, Use_Formal => null;

      package Set_Iterator_Interfaces is new
        Ada.Iterator_Interfaces (Cursor, Has_Element);

      function Empty_Set return Set
        with Global => null;
      --  This is a constant in the RM

      procedure Assign
        (Target : in out Hashed_Sets.Set; Source : Set);
      function Copy (Source : Hashed_Sets.Set) return Set;

      type Constant_Reference_Type
        (Element : not null access constant Element_Type) is
        limited private
        with Implicit_Dereference => Element;

      function Constant_Reference
        (Container : Set; Position : Cursor)
         return Constant_Reference_Type
        with Global => null, Use_Formal => null;

      function "=" (Left, Right : Set) return Boolean;
      function Equivalent_Sets (Left, Right : Set) return Boolean;
      function Empty (Capacity : Count_Type := 0) return Set
        with Global => null;
      function To_Set (New_Item : Element_Type) return Set;
      function Capacity (Container : Set) return Count_Type
        with Global => null, Use_Formal => null;
      function Length (Container : Set) return Count_Type
        with Global => null, Use_Formal => null;
      function Is_Empty (Container : Set) return Boolean
        with Global => null, Use_Formal => null;
      function Element
        (Container : Set; Position : Cursor) return Element_Type
        with Global => null, Use_Formal => Element_Type;
      procedure Query_Element
        (Container : Set; Position : Cursor;
         Process : not null access procedure (Element : Element_Type));
      function Union (Left, Right : Set) return Set;
      function "or" (Left, Right : Set) return Set renames Union;
      function Intersection (Left, Right : Set) return Set;
      function "and" (Left, Right : Set) return Set renames Intersection;
      function Difference (Left, Right : Set) return Set;
      function "-" (Left, Right : Set) return Set renames Difference;
      function Symmetric_Difference (Left, Right : Set) return Set;
      function "xor" (Left, Right : Set) return Set
        renames Symmetric_Difference;
      function Overlap (Left, Right : Set) return Boolean;
      function Is_Subset (Subset : Set; Of_Set : Set) return Boolean;
      function First (Container : Set) return Cursor
        with Global => null, Use_Formal => null;
      function Next (Container : Set; Position : Cursor) return Cursor
        with Global => null, Use_Formal => null;
      procedure Next (Container : Set; Position : in out Cursor)
        with Global => null, Use_Formal => null;
      function Find (Container : Set; Item : Element_Type) return Cursor;
      function Contains (Container : Set; Item : Element_Type) return Boolean;
      procedure Iterate
        (Container : Set;
         Process : not null access procedure (Position : Cursor))
        with Allows_Exit;
      function Iterate (Container : Set)
        return Set_Iterator_Interfaces.Parallel_Iterator'Class;

   private

      type Owned_Access is access all Hashed_Sets.Set;

      type Set (Base : not null access Hashed_Sets.Set) is
        new Ada.Finalization.Limited_Controlled with
      record
         Owned : Owned_Access;  --  Null for a view
         Mark  : Tampering.Mark;
      end record;
      overriding procedure Initialize (Container : in out Set);
      overriding procedure Finalize (Container : in out Set);

      type Cursor is record
         Outer : Hashed_Sets.Cursor;
      end record;

      type Constant_Reference_Type
        (Element : not null access constant Element_Type) is
        limited null record;

   end Stable;

   --  End of the text written by make_stable_containers.py

private

   type Set is new Ada.Finalization.Controlled with record
      Data : Implementation.Table_Access;
   end record
     with Put_Image => Put_Image, Read => Read_Items, Write => Write_Items;
   procedure Read_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Set);
   procedure Write_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in Set);
   procedure Put_Image
     (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      Arg    : in Set);
   overriding procedure Adjust (Container : in out Set);
   overriding procedure Finalize (Container : in out Set);

   type Cursor is record
      Data : Implementation.Table_Access;
      Node : Implementation.Node_Access;
   end record
     with Read => Read_Cursor, Write => Write_Cursor;
   procedure Read_Cursor
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Cursor);
   procedure Write_Cursor
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in Cursor);
   --  These raise Program_Error
   No_Element : constant Cursor := (Data => null, Node => null);

   package Chunked is new Ada.Containers.Chunked_Iterators
     (Cursor, Set_Iterator_Interfaces);

   type Iterator is new Chunked.Splitter with
   record
      Data  : Implementation.Table_Access;
      Start : Implementation.Node_Access;  --  Null means the whole set
   end record;
   overriding function First (Object : Iterator) return Cursor;
   overriding function Next
     (Object : Iterator; Position : Cursor) return Cursor;

end Ada.Containers.Hashed_Sets;
