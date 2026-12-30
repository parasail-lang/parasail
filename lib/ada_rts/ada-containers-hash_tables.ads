--  Implementation of the hashed maps and sets.  Nodes never move, so cursors
--  can refer to them.  The nodes are also in a list, in the order in which
--  they were inserted, which is the order of iteration.
--  This is not part of the RM.  See also Ada.Containers.Ordered_Trees.

with Ada.Containers.Tampering;

generic
   type Key_Type (<>) is private;
   type Element_Type (<>) is private;
   with function Hash (Key : Key_Type) return Hash_Type;
   with function Equivalent_Keys (Left, Right : Key_Type) return Boolean;
package Ada.Containers.Hash_Tables
  with Nonblocking
is
   pragma Preelaborate;

   type Key_Access is access all Key_Type;
   type Element_Access is access all Element_Type;

   type Node;
   type Node_Access is access Node;
   type Node is record
      Key       : Key_Access;
      Element   : Element_Access;  --  Null in a set
      Hash_Code : Hash_Type := 0;
      Chain     : Node_Access;     --  Next one in the same bucket
      Before, After : Node_Access;
   end record;

   type Bucket_Array is array (Hash_Type range <>) of Node_Access;
   type Bucket_Access is access Bucket_Array;

   type Table is limited record
      Buckets     : Bucket_Access;
      Size        : Hash_Type := 0;  --  Number of buckets
      Length      : Natural := 0;
      Head, Tail  : Node_Access;
      Counts      : aliased Tampering.Tamper_Counts;
   end record;
   type Table_Access is access Table;
   --  Null means empty

   function Equivalent (Left, Right : Key_Type) return Boolean
     renames Equivalent_Keys;

   function Length (T : Table_Access) return Natural;
   function Capacity (T : Table_Access) return Natural;
   procedure Reserve (T : in out Table_Access; Capacity : Natural);
   function First (T : Table_Access) return Node_Access;
   function Next (N : Node_Access) return Node_Access;

   function Find (T : Table_Access; Key : Key_Type) return Node_Access;
   --  Return null if there is no such node

   procedure Insert
     (T : in out Table_Access; Key : Key_Type;
      N : out Node_Access; Inserted : out Boolean);
   --  Add a node without an element, unless there is one with the same key

   procedure Delete (T : Table_Access; N : Node_Access);
   procedure Replace_Key (T : Table_Access; N : Node_Access; Key : Key_Type);
   --  Give N another key, which no other node of T has
   procedure Clear (T : Table_Access);
   procedure Free (T : in out Table_Access);
   --  Raise Program_Error if tampering is prohibited
   function Copy (T : Table_Access) return Table_Access;

   function Cursors_Prohibited (T : Table_Access) return Boolean is
     (T /= null and then Tampering.Cursors_Prohibited (T.Counts));
   function Elements_Prohibited (T : Table_Access) return Boolean is
     (T /= null and then Tampering.Elements_Prohibited (T.Counts));
   procedure Check_Cursors (T : Table_Access);
   procedure Check_Elements (T : Table_Access);
   --  Raise Program_Error if this kind of tampering is prohibited

end Ada.Containers.Hash_Tables;
