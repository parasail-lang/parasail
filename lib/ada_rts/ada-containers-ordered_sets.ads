--  Ada.Containers.Ordered_Sets (RM A.18.9)
--
--  Element_Type can be indefinite, so that Indefinite_Ordered_Sets is the
--  same package.
--  TBD: There is no Update_Element_Preserving_Key or Reference_Preserving_Key.

with Ada.Containers.Ordered_Trees;
with Ada.Finalization;
with Ada.Containers.Chunked_Iterators;
with Ada.Containers.Tampering;
with Ada.Iterator_Interfaces;
with Ada.Strings.Text_Buffers;

generic
   type Element_Type (<>) is private;
   with function "<" (Left, Right : Element_Type) return Boolean is <>;
   with function "=" (Left, Right : Element_Type) return Boolean is <>;
package Ada.Containers.Ordered_Sets
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   package Implementation is new
     Ada.Containers.Ordered_Trees (Element_Type, Boolean, "<");
   --  Not part of the RM.  The elements of the set are the keys.

   function Equivalent_Elements (Left, Right : Element_Type) return Boolean;

   type Set is tagged private
     with Constant_Indexing => Constant_Reference,
          Default_Iterator  => Iterate,
          Iterator_Element  => Element_Type,
          Aggregate         => (Empty       => Empty,
                                Add_Unnamed => Include);

   type Cursor is private;
   No_Element : constant Cursor;

   function Has_Element (Position : Cursor) return Boolean
     with Global => in all, Use_Formal => null;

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
   function Empty return Set
     with Global => null;
   function To_Set (New_Item : Element_Type) return Set;

   function Length (Container : Set) return Count_Type
     with Global => null, Use_Formal => null;
   function Is_Empty (Container : Set) return Boolean
     with Global => null, Use_Formal => null;
   procedure Clear (Container : in out Set);

   function Element (Position : Cursor) return Element_Type
     with Global => in all, Use_Formal => Element_Type;
   procedure Replace_Element
     (Container : in out Set; Position : Cursor; New_Item : Element_Type);
   procedure Query_Element
     (Position : Cursor;
      Process : not null access procedure (Element : Element_Type))
     with Global => in all;

   --  While a reference exists, tampering with elements is prohibited
   type Constant_Reference_Type is record
      Element : Implementation.Key_Access;
      Mark    : Tampering.Reference_Mark;
   end record with Implicit_Dereference => Element;
   function Constant_Reference
     (Container : Set; Position : Cursor) return Constant_Reference_Type
     with Global => null, Use_Formal => null;

   procedure Assign (Target : in out Set; Source : Set);
   function Copy (Source : Set) return Set;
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
   procedure Delete_First (Container : in out Set);
   procedure Delete_Last (Container : in out Set);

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
   function First_Element (Container : Set) return Element_Type;
   function Last (Container : Set) return Cursor
     with Global => null, Use_Formal => null;
   function Last_Element (Container : Set) return Element_Type;
   function Next (Position : Cursor) return Cursor
     with Global => in all, Use_Formal => null;
   procedure Next (Position : in out Cursor)
     with Global => in all, Use_Formal => null;
   function Previous (Position : Cursor) return Cursor
     with Global => in all, Use_Formal => null;
   procedure Previous (Position : in out Cursor)
     with Global => in all, Use_Formal => null;

   function Find (Container : Set; Item : Element_Type) return Cursor;
   function Floor (Container : Set; Item : Element_Type) return Cursor;
   function Ceiling (Container : Set; Item : Element_Type) return Cursor;
   function Contains (Container : Set; Item : Element_Type) return Boolean;

   function "<" (Left, Right : Cursor) return Boolean
     with Global => in all;
   function ">" (Left, Right : Cursor) return Boolean
     with Global => in all;

   procedure Iterate
     (Container : Set;
      Process : not null access procedure (Position : Cursor))
     with Allows_Exit;
   procedure Reverse_Iterate
     (Container : Set;
      Process : not null access procedure (Position : Cursor))
     with Allows_Exit;
   function Iterate (Container : Set)
     return Set_Iterator_Interfaces.Parallel_Reversible_Iterator'Class;
   function Iterate (Container : Set; Start : Cursor)
     return Set_Iterator_Interfaces.Reversible_Iterator'Class;

private

   type Set is new Ada.Finalization.Controlled with record
      Data : Implementation.Table_Access;
   end record
     with Put_Image => Put_Image;
   procedure Put_Image
     (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      Arg    : in Set);
   overriding procedure Adjust (Container : in out Set);
   overriding procedure Finalize (Container : in out Set);

   type Cursor is record
      Data : Implementation.Table_Access;
      Node : Implementation.Node_Access;
   end record;
   No_Element : constant Cursor := (Data => null, Node => null);

   package Chunked is new Ada.Containers.Chunked_Iterators
     (Cursor, Set_Iterator_Interfaces);

   type Iterator is new Chunked.Splitter
     and Set_Iterator_Interfaces.Parallel_Reversible_Iterator with
   record
      Data  : Implementation.Table_Access;
      Start : Implementation.Node_Access;  --  Null means the whole set
   end record;
   overriding function First (Object : Iterator) return Cursor;
   overriding function Next
     (Object : Iterator; Position : Cursor) return Cursor;
   overriding function Last (Object : Iterator) return Cursor;
   overriding function Previous
     (Object : Iterator; Position : Cursor) return Cursor;

end Ada.Containers.Ordered_Sets;
