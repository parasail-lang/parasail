--  Loops over containers that exist until the loop is complete: no warnings
with Ada.Containers.Multiway_Trees;
with Ada.Containers.Vectors;
with Ada.Finalization;
with Ada.Iterator_Interfaces;
with Ada.Text_IO; use Ada.Text_IO;

procedure Lasting is

   package Integers is new Ada.Containers.Vectors (Positive, Integer);
   use Integers;
   package Lists is new Ada.Containers.Vectors (Positive, Integers.Vector);

   package Trees is new Ada.Containers.Multiway_Trees (Integer);

   type Pointer is access all Vector;
   type Pair is record
      Items : Vector;
      Other : Pointer;
   end record;
   type Vector_Array is array (1 .. 2) of Vector;

   V : aliased Vector := [1, 2];
   P : Pair := (Items => [3, 4], Other => V'Access);
   A : Vector_Array := [[5], [6]];
   L : Lists.Vector;
   T : Trees.Tree;

   function Two return Vector is ([7, 8]);
   function To_V return Pointer is (V'Access);
   function Paired return Pair is (P);

   procedure Show (C : Cursor) is
   begin
      Put (Element (C)'Image);
   end Show;

   --  An iterator that has nothing to do with Ada.Containers
   package Countdowns is
      type Position is new Integer;
      function Is_Valid (P : Position) return Boolean is (P > 0);
      package Iterators is new Ada.Iterator_Interfaces (Position, Is_Valid);
      type Counter is new Ada.Finalization.Controlled
        and Iterators.Forward_Iterator with null record;
      overriding function First (Object : Counter) return Position is (3);
      overriding function Next
        (Object : Counter; P : Position) return Position is (P - 1);
      type Countdown is null record;
      function Start return Countdown is (null record);
      function Count_Down (C : Countdown)
        return Iterators.Forward_Iterator'Class is
        (Counter'(Ada.Finalization.Controlled with null record));
   end Countdowns;

begin
   L.Append (V);
   T.Append_Child (T.Root, 9);
   for C in V.Iterate loop
      Show (C);
   end loop;
   for C in Iterate (V) loop
      Show (C);
   end loop;
   for C in V.Iterate (Start => V.First) loop
      Show (C);
   end loop;
   for C in P.Items.Iterate loop
      Show (C);
   end loop;
   for C in A (2).Iterate loop
      Show (C);
   end loop;
   for C in L (1).Iterate loop
      Show (C);
   end loop;
   for C in Vector (V).Iterate loop
      Show (C);
   end loop;
   for C in P.Other.all.Iterate loop
      Show (C);
   end loop;
   New_Line;

   --  Functions with an access result
   for C in To_V.all.Iterate loop
      Show (C);
   end loop;
   for C in Iterate (To_V.all) loop
      Show (C);
   end loop;
   for C in Paired.Other.all.Iterate loop
      Show (C);
   end loop;
   New_Line;

   --  What the warning suggests
   for E of Two loop
      Put (E'Image);
   end loop;
   declare
      R : Vector renames Two;
   begin
      for C in R.Iterate loop
         Show (C);
      end loop;
   end;
   New_Line;

   for C in Countdowns.Count_Down (Countdowns.Start) loop
      Put (C'Image);
   end loop;
   New_Line;

   --  Only the cursor is a temporary
   for C in Trees.Iterate_Subtree (Trees.First_Child (T.Root)) loop
      Put (Trees.Element (C)'Image);
   end loop;
   for C in T.Iterate_Children (T.Root) loop
      Put (Trees.Element (C)'Image);
   end loop;
   New_Line;
end Lasting;
