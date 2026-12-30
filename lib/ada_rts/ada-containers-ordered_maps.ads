--  Ada.Containers.Ordered_Maps (RM A.18.6)
--
--  Key_Type and Element_Type can be indefinite, so that
--  Indefinite_Ordered_Maps is the same package.
--
--  build/make_bounded_containers.py makes the bounded version from this one.

with Ada.Containers.Ordered_Trees;
with Ada.Finalization;
with Ada.Containers.Chunked_Iterators;
with Ada.Containers.Tampering;
with Ada.Iterator_Interfaces;
with Ada.Streams;
with Ada.Strings.Text_Buffers;

generic
   type Key_Type (<>) is private;
   type Element_Type (<>) is private;
   with function "<" (Left, Right : Key_Type) return Boolean is <>;
   with function "=" (Left, Right : Element_Type) return Boolean is <>;
package Ada.Containers.Ordered_Maps
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   package Implementation is new
     Ada.Containers.Ordered_Trees (Key_Type, Element_Type, "<");
   --  Not part of the RM

   function Equivalent_Keys (Left, Right : Key_Type) return Boolean;

   type Map is tagged private
     with Constant_Indexing => Constant_Reference,
          Variable_Indexing => Reference,
          Default_Iterator  => Iterate,
          Iterator_Element  => Element_Type,
          Iterator_View     => Stable.Map,
          Aggregate         => (Empty     => Empty,
                                Add_Named => Insert);

   type Cursor is private;
   No_Element : constant Cursor;

   function Has_Element (Position : Cursor) return Boolean
     with Global => in all, Use_Formal => null;
   function Has_Element (Container : Map; Position : Cursor) return Boolean
     with Global => null, Use_Formal => null;

   package Map_Iterator_Interfaces is new
     Ada.Iterator_Interfaces (Cursor, Has_Element);

   overriding function "=" (Left, Right : Map) return Boolean;

   function Tampering_With_Cursors_Prohibited
     (Container : Map) return Boolean
     with Global => null, Use_Formal => null;
   function Tampering_With_Elements_Prohibited
     (Container : Map) return Boolean
     with Global => null, Use_Formal => null;
   --  False if Element_Type is definite, since an element is then replaced
   --  without moving it

   function Empty_Map return Map
     with Global => null;
   --  This is a constant in the RM
   function Empty return Map
     with Global => null;

   function Length (Container : Map) return Count_Type
     with Global => null, Use_Formal => null;
   function Is_Empty (Container : Map) return Boolean
     with Global => null, Use_Formal => null;
   procedure Clear (Container : in out Map);

   function Key (Position : Cursor) return Key_Type
     with Global => in all, Use_Formal => Key_Type;
   function Key (Container : Map; Position : Cursor) return Key_Type
     with Global => null, Use_Formal => Key_Type;
   function Element (Position : Cursor) return Element_Type
     with Global => in all, Use_Formal => Element_Type;
   function Element
     (Container : Map; Position : Cursor) return Element_Type
     with Global => null, Use_Formal => Element_Type;
   procedure Replace_Element
     (Container : in out Map; Position : Cursor; New_Item : Element_Type);

   procedure Query_Element
     (Position : Cursor;
      Process : not null access procedure
        (Key : Key_Type; Element : Element_Type))
     with Global => in all;
   procedure Query_Element
     (Container : Map; Position : Cursor;
      Process : not null access procedure
        (Key : Key_Type; Element : Element_Type));
   procedure Update_Element
     (Container : in out Map; Position : Cursor;
      Process : not null access procedure
        (Key : Key_Type; Element : in out Element_Type));

   --  While a reference exists, tampering with elements is prohibited
   type Constant_Reference_Type is record
      Element : access constant Element_Type;
      Mark    : Tampering.Reference_Mark;
   end record with Implicit_Dereference => Element;
   type Reference_Type is record
      Element : Implementation.Element_Access;
      Mark    : Tampering.Reference_Mark;
   end record with Implicit_Dereference => Element;

   function Constant_Reference
     (Container : Map; Position : Cursor) return Constant_Reference_Type
     with Global => null, Use_Formal => null;
   function Reference
     (Container : in out Map; Position : Cursor) return Reference_Type
     with Global => null, Use_Formal => null;
   function Constant_Reference
     (Container : Map; Key : Key_Type) return Constant_Reference_Type
     with Global => null, Use_Formal => null;
   function Reference
     (Container : in out Map; Key : Key_Type) return Reference_Type
     with Global => null, Use_Formal => null;

   procedure Assign (Target : in out Map; Source : Map);
   function Copy (Source : Map) return Map;
   procedure Move (Target : in out Map; Source : in out Map);

   procedure Insert
     (Container : in out Map; Key : Key_Type; New_Item : Element_Type;
      Position : out Cursor; Inserted : out Boolean);
   procedure Insert
     (Container : in out Map; Key : Key_Type;
      Position : out Cursor; Inserted : out Boolean);
   --  The element has the default value.  This is not in the packages for
   --  indefinite elements.
   procedure Insert
     (Container : in out Map; Key : Key_Type; New_Item : Element_Type);
   procedure Include
     (Container : in out Map; Key : Key_Type; New_Item : Element_Type);
   procedure Replace
     (Container : in out Map; Key : Key_Type; New_Item : Element_Type);
   procedure Exclude (Container : in out Map; Key : Key_Type);
   procedure Delete (Container : in out Map; Key : Key_Type);
   procedure Delete (Container : in out Map; Position : in out Cursor);
   procedure Delete_First (Container : in out Map);
   procedure Delete_Last (Container : in out Map);

   function First (Container : Map) return Cursor
     with Global => null, Use_Formal => null;
   function First_Key (Container : Map) return Key_Type;
   function First_Element (Container : Map) return Element_Type;
   function Last (Container : Map) return Cursor
     with Global => null, Use_Formal => null;
   function Last_Key (Container : Map) return Key_Type;
   function Last_Element (Container : Map) return Element_Type;
   function Next (Position : Cursor) return Cursor
     with Global => in all, Use_Formal => null;
   procedure Next (Position : in out Cursor)
     with Global => in all, Use_Formal => null;
   function Next (Container : Map; Position : Cursor) return Cursor
     with Global => null, Use_Formal => null;
   procedure Next (Container : Map; Position : in out Cursor)
     with Global => null, Use_Formal => null;
   function Previous (Position : Cursor) return Cursor
     with Global => in all, Use_Formal => null;
   procedure Previous (Position : in out Cursor)
     with Global => in all, Use_Formal => null;
   function Previous (Container : Map; Position : Cursor) return Cursor
     with Global => null, Use_Formal => null;
   procedure Previous (Container : Map; Position : in out Cursor)
     with Global => null, Use_Formal => null;

   function Find (Container : Map; Key : Key_Type) return Cursor;
   function Element (Container : Map; Key : Key_Type) return Element_Type;
   function Floor (Container : Map; Key : Key_Type) return Cursor;
   function Ceiling (Container : Map; Key : Key_Type) return Cursor;
   function Contains (Container : Map; Key : Key_Type) return Boolean;

   function "<" (Left, Right : Cursor) return Boolean
     with Global => in all;
   function ">" (Left, Right : Cursor) return Boolean
     with Global => in all;
   function "<" (Left : Cursor; Right : Key_Type) return Boolean
     with Global => in all;
   function ">" (Left : Cursor; Right : Key_Type) return Boolean
     with Global => in all;
   function "<" (Left : Key_Type; Right : Cursor) return Boolean
     with Global => in all;
   function ">" (Left : Key_Type; Right : Cursor) return Boolean
     with Global => in all;

   procedure Iterate
     (Container : Map;
      Process : not null access procedure (Position : Cursor))
     with Allows_Exit;
   procedure Reverse_Iterate
     (Container : Map;
      Process : not null access procedure (Position : Cursor))
     with Allows_Exit;
   function Iterate (Container : Map)
     return Map_Iterator_Interfaces.Parallel_Reversible_Iterator'Class;
   function Iterate (Container : Map; Start : Cursor)
     return Map_Iterator_Interfaces.Reversible_Iterator'Class;

   --  Written by build/make_stable_containers.py; do not edit.

   package Stable is

      type Map (Base : not null access Ordered_Maps.Map) is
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
        (Container : Map; Position : Cursor) return Boolean
        with Global => null, Use_Formal => null;

      package Map_Iterator_Interfaces is new
        Ada.Iterator_Interfaces (Cursor, Has_Element);

      function Empty_Map return Map
        with Global => null;
      --  This is a constant in the RM

      procedure Assign
        (Target : in out Ordered_Maps.Map; Source : Map);
      function Copy (Source : Ordered_Maps.Map) return Map;

      type Constant_Reference_Type
        (Element : not null access constant Element_Type) is
        limited private
        with Implicit_Dereference => Element;
      type Reference_Type
        (Element : not null access Element_Type) is
        limited private
        with Implicit_Dereference => Element;

      function Constant_Reference
        (Container : Map; Position : Cursor)
         return Constant_Reference_Type
        with Global => null, Use_Formal => null;
      function Reference
        (Container : in out Map; Position : Cursor)
         return Reference_Type
        with Global => null, Use_Formal => null;
      function Constant_Reference
        (Container : Map; Key : Key_Type)
         return Constant_Reference_Type
        with Global => null, Use_Formal => null;
      function Reference
        (Container : in out Map; Key : Key_Type)
         return Reference_Type
        with Global => null, Use_Formal => null;

      function "=" (Left, Right : Map) return Boolean;
      function Empty return Map
        with Global => null;
      function Length (Container : Map) return Count_Type
        with Global => null, Use_Formal => null;
      function Is_Empty (Container : Map) return Boolean
        with Global => null, Use_Formal => null;
      function Key (Container : Map; Position : Cursor) return Key_Type
        with Global => null, Use_Formal => Key_Type;
      function Element
        (Container : Map; Position : Cursor) return Element_Type
        with Global => null, Use_Formal => Element_Type;
      procedure Replace_Element
        (Container : in out Map; Position : Cursor; New_Item : Element_Type);
      procedure Query_Element
        (Container : Map; Position : Cursor;
         Process : not null access procedure
           (Key : Key_Type; Element : Element_Type));
      procedure Update_Element
        (Container : in out Map; Position : Cursor;
         Process : not null access procedure
           (Key : Key_Type; Element : in out Element_Type));
      procedure Replace
        (Container : in out Map; Key : Key_Type; New_Item : Element_Type);
      function First (Container : Map) return Cursor
        with Global => null, Use_Formal => null;
      function First_Key (Container : Map) return Key_Type;
      function First_Element (Container : Map) return Element_Type;
      function Last (Container : Map) return Cursor
        with Global => null, Use_Formal => null;
      function Last_Key (Container : Map) return Key_Type;
      function Last_Element (Container : Map) return Element_Type;
      function Next (Container : Map; Position : Cursor) return Cursor
        with Global => null, Use_Formal => null;
      procedure Next (Container : Map; Position : in out Cursor)
        with Global => null, Use_Formal => null;
      function Previous (Container : Map; Position : Cursor) return Cursor
        with Global => null, Use_Formal => null;
      procedure Previous (Container : Map; Position : in out Cursor)
        with Global => null, Use_Formal => null;
      function Find (Container : Map; Key : Key_Type) return Cursor;
      function Element (Container : Map; Key : Key_Type) return Element_Type;
      function Floor (Container : Map; Key : Key_Type) return Cursor;
      function Ceiling (Container : Map; Key : Key_Type) return Cursor;
      function Contains (Container : Map; Key : Key_Type) return Boolean;
      procedure Iterate
        (Container : Map;
         Process : not null access procedure (Position : Cursor))
        with Allows_Exit;
      procedure Reverse_Iterate
        (Container : Map;
         Process : not null access procedure (Position : Cursor))
        with Allows_Exit;
      function Iterate (Container : Map)
        return Map_Iterator_Interfaces.Parallel_Reversible_Iterator'Class;
      function Iterate (Container : Map; Start : Cursor)
        return Map_Iterator_Interfaces.Reversible_Iterator'Class;

   private

      type Owned_Access is access all Ordered_Maps.Map;

      type Map (Base : not null access Ordered_Maps.Map) is
        new Ada.Finalization.Limited_Controlled with
      record
         Owned : Owned_Access;  --  Null for a view
         Mark  : Tampering.Mark;
      end record;
      overriding procedure Initialize (Container : in out Map);
      overriding procedure Finalize (Container : in out Map);

      type Cursor is record
         Outer : Ordered_Maps.Cursor;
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

   type Map is new Ada.Finalization.Controlled with record
      Data : Implementation.Table_Access;
   end record
     with Put_Image => Put_Image, Read => Read_Items, Write => Write_Items;
   procedure Read_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Map);
   procedure Write_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in Map);
   procedure Put_Image
     (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      Arg    : in Map);
   overriding procedure Adjust (Container : in out Map);
   overriding procedure Finalize (Container : in out Map);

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
     (Cursor, Map_Iterator_Interfaces);

   type Iterator is new Chunked.Splitter
     and Map_Iterator_Interfaces.Parallel_Reversible_Iterator with
   record
      Data  : Implementation.Table_Access;
      Start : Implementation.Node_Access;  --  Null means the whole map
   end record;
   overriding function First (Object : Iterator) return Cursor;
   overriding function Next
     (Object : Iterator; Position : Cursor) return Cursor;
   overriding function Last (Object : Iterator) return Cursor;
   overriding function Previous
     (Object : Iterator; Position : Cursor) return Cursor;

end Ada.Containers.Ordered_Maps;
