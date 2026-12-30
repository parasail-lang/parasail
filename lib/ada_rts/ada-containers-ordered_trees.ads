--  Implementation of the ordered maps and sets: a balanced binary tree (a
--  "treap", where each node has a pseudo-random priority that is no greater
--  than that of its parent).  Nodes never move, so cursors can refer to them.
--  This is not part of the RM.  See also Ada.Containers.Hash_Tables, which has
--  the same operations, except for those that need an order.

with Ada.Containers.Tampering;

generic
   type Key_Type (<>) is private;
   type Element_Type (<>) is private;
   with function "<" (Left, Right : Key_Type) return Boolean is <>;
package Ada.Containers.Ordered_Trees
  with Nonblocking
is
   pragma Preelaborate;

   type Key_Access is access all Key_Type;
   type Element_Access is access all Element_Type;

   type Node;
   type Node_Access is access Node;
   type Node is record
      Key      : Key_Access;
      Element  : Element_Access;  --  Null in a set
      Parent, Left, Right : Node_Access;
      Priority : Natural := 0;
   end record;

   type Table is limited record
      Root   : Node_Access;
      Length : Natural := 0;
      Seed   : Natural := 1;  --  For the priorities
      Counts : aliased Tampering.Tamper_Counts;
   end record;
   type Table_Access is access Table;
   --  Null means empty

   function Equivalent (Left, Right : Key_Type) return Boolean;

   function Length (T : Table_Access) return Natural;
   function First (T : Table_Access) return Node_Access;
   function Last (T : Table_Access) return Node_Access;
   function Next (N : Node_Access) return Node_Access;
   function Previous (N : Node_Access) return Node_Access;

   function Find (T : Table_Access; Key : Key_Type) return Node_Access;
   function Floor (T : Table_Access; Key : Key_Type) return Node_Access;
   function Ceiling (T : Table_Access; Key : Key_Type) return Node_Access;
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

end Ada.Containers.Ordered_Trees;
