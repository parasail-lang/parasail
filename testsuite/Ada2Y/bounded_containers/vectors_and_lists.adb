--  Bounded vectors and lists (RM A.18.19, A.18.20)
with Ada.Containers.Bounded_Doubly_Linked_Lists;
with Ada.Containers.Bounded_Vectors;
with Ada.Containers.Doubly_Linked_Lists;
with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;

procedure Vectors_And_Lists is
   use Ada.Containers;

   type Count is new Integer with Default_Value => 100;
   subtype Digit is Positive range 1 .. 4;

   package Vectors is new Bounded_Vectors (Positive, Count);
   package Small is new Bounded_Vectors (Digit, Count);
   package Lists is new Bounded_Doubly_Linked_Lists (Count);
   package List_Sorting is new Lists.Generic_Sorting;
   package Vector_Sorting is new Vectors.Generic_Sorting;
   package Unbounded_Vectors is new Ada.Containers.Vectors (Positive, Count);
   package Unbounded_Lists is new Doubly_Linked_Lists (Count);

   use type Vectors.Vector, Lists.List;

   procedure Expect (Text : String; Action : not null access procedure) is
   begin
      Action.all;
      Put_Line (Text & ": no exception");
   exception
      when Capacity_Error => Put_Line (Text & ": Capacity_Error");
      when Constraint_Error => Put_Line (Text & ": Constraint_Error");
      when Program_Error => Put_Line (Text & ": Program_Error");
   end Expect;

   procedure Show (V : Vectors.Vector) is
   begin
      Put (" (capacity" & V.Capacity'Image & ")");
      for E of V loop
         Put (E'Image);
      end loop;
      New_Line;
   end Show;

   procedure Show (L : Lists.List) is
   begin
      Put (" (capacity" & L.Capacity'Image & ")");
      for E of L loop
         Put (E'Image);
      end loop;
      New_Line;
   end Show;

   V : Vectors.Vector (5);
   W : Vectors.Vector := [1, 2, 3, 4];
   L : Lists.List (5);
   M : Lists.List (4);

   procedure Assign_Vector is
   begin
      V := W;
   end Assign_Vector;

   procedure Append_To_Full is
   begin
      V.Append (6);
   end Append_To_Full;

   procedure Insert_Three is
   begin
      W.Insert (Before => 1, New_Item => 9, Count => 3);
   end Insert_Three;

   procedure Reserve is
   begin
      V.Reserve_Capacity (6);
   end Reserve;

   procedure Set_Length is
   begin
      V.Set_Length (6);
   end Set_Length;

   procedure Copy_Too_Small is
      Copy : constant Vectors.Vector := V.Copy (Capacity => 2);
   begin
      Show (Copy);
   end Copy_Too_Small;

   procedure Index_Range is
      D : Small.Vector (10);
   begin
      D.Append (1, Count => 5);
   end Index_Range;

   procedure Assign_List is
   begin
      M.Assign (L);
   end Assign_List;

   procedure Splice_Lists is
   begin
      L.Splice (Lists.No_Element, M);
   end Splice_Lists;

   procedure Splice_One is
      Position : Lists.Cursor := M.First;
   begin
      L.Splice (Lists.No_Element, M, Position);
   end Splice_One;

   procedure Prepend_To_Full is
   begin
      L.Prepend (0);
   end Prepend_To_Full;

   procedure Copy_List is
      Copy : constant Lists.List := L.Copy (Capacity => 2);
   begin
      Show (Copy);
   end Copy_List;

   procedure Tamper is
   begin
      for C in V.Iterate loop
         V.Append (1);
      end loop;
   end Tamper;

   procedure Tamper_With_List is
   begin
      for E of L loop
         L.Delete_First;
      end loop;
   end Tamper_With_List;

   C : Vectors.Cursor;
   P : Lists.Cursor;
begin
   Put ("aggregate"); Show (W);
   Expect ("other capacity", Assign_Vector'Access);
   V.Assign (W);
   V.Append (5);
   Put ("appended"); Show (V);
   Expect ("full", Append_To_Full'Access);
   Expect ("insert", Insert_Three'Access);
   Expect ("reserve", Reserve'Access);
   Expect ("length", Set_Length'Access);
   Expect ("copy", Copy_Too_Small'Access);
   Expect ("index range", Index_Range'Access);
   Put ("unchanged"); Show (V); Show (W);
   Put ("copy"); Show (V.Copy); Show (V.Copy (Capacity => 8));
   Put ("empty"); Show (Vectors.Empty (3)); Show (Vectors.Empty_Vector);
   Put ("&"); Show (W & V); Show (W & 9); Show (9 & W); Show (8 & 9);
   Put ("To_Vector"); Show (Vectors.To_Vector (3));
   Show (Vectors.To_Vector (7, 2));
   Put_Line (Boolean'Image (W = V.Copy (9)));
   V.Delete (2, 2);
   C := V.First;
   V.Insert (C, Position => C, Count => 2);
   Put ("default values"); Show (V);
   V (C) := 50;
   Vector_Sorting.Sort (V);
   V.Reverse_Elements;
   Put ("sorted"); Show (V);
   Expect ("tampering", Tamper'Access);
   V.Move (W);
   Put ("moved"); Show (V); Show (W);

   for I in Count range 1 .. 4 loop
      L.Prepend (I);
   end loop;
   Put ("list"); Show (L);
   Put ("copy"); Show (L.Copy); Show (L.Copy (Capacity => 9));
   Expect ("copy", Copy_List'Access);
   M.Assign (L);
   L.Append (0);
   Expect ("assign", Assign_List'Access);
   Expect ("splice", Splice_Lists'Access);
   Expect ("splice one", Splice_One'Access);
   Expect ("prepend", Prepend_To_Full'Access);
   Expect ("tampering", Tamper_With_List'Access);
   List_Sorting.Sort (L);
   List_Sorting.Sort (M);
   Put ("sorted"); Show (L); Show (M);
   L.Delete_First (3);
   P := L.Last;
   L.Insert (P, P);
   Put ("default value"); Show (L);
   M.Delete_First (3);
   List_Sorting.Merge (L, M);
   Put ("merged"); Show (L); Show (M);
   L.Splice (L.First, L.Last);
   Put ("spliced"); Show (L);
   M.Move (L);
   Put ("moved"); Show (L); Show (M);
   Put_Line (Boolean'Image (L = Lists.Empty_List) & L.Contains (3)'Image
             & M.Contains (3)'Image);

   declare
      U : Unbounded_Vectors.Vector;
      K : Unbounded_Lists.List;
      Position : Unbounded_Lists.Cursor;
   begin
      U.Insert (Before => 1, Count => 2);
      U.Insert_Space (Before => 1, Count => 1);
      K.Insert (K.First, Position, 3);
      for E of U loop
         Put (E'Image);
      end loop;
      for E of K loop
         Put (E'Image);
      end loop;
      New_Line;
   end;
end Vectors_And_Lists;
