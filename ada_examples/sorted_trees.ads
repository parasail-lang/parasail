--  A sorted binary tree that frees its nodes when it goes out of scope, and
--  makes a copy of them when it is assigned

with Ada.Finalization;
generic
   type Key is private;
   type Value is private;
   with function "<" (Left, Right : Key) return Boolean is <>;
package Sorted_Trees is

   type Tree is new Ada.Finalization.Controlled with private;

   procedure Insert (T : in out Tree; K : Key; V : Value);
   --  Set the value for K, which might be in the tree already

   function Contains (T : Tree; K : Key) return Boolean;
   function Element (T : Tree; K : Key) return Value;
   --  Return the value for K, or raise Not_Found

   function Size (T : Tree) return Natural;
   function Height (T : Tree) return Natural;

   generic
      with procedure Process (K : Key; V : Value);
   procedure Iterate (T : Tree);
   --  Call Process for each key in ascending order

   Not_Found : exception;

   function Nodes_In_Use return Natural;

private
   type Node;
   type Link is access Node;
   type Node is record
      K : Key;
      V : Value;
      Left, Right : Link;
   end record;

   type Tree is new Ada.Finalization.Controlled with record
      Root : Link;
      Size : Natural := 0;
   end record;

   overriding procedure Adjust (T : in out Tree);
   overriding procedure Finalize (T : in out Tree);
end Sorted_Trees;
