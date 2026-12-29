--  Quantified expressions over containers and iterators
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Vectors;
with Ada.Containers.Ordered_Maps;
with Ada.Containers.Indefinite_Doubly_Linked_Lists;
procedure Containers is
   package V is new Ada.Containers.Vectors (Positive, Integer);
   package M is new Ada.Containers.Ordered_Maps (Integer, Character);
   package Lists is new Ada.Containers.Indefinite_Doubly_Linked_Lists (String);
   package VV is new Ada.Containers.Vectors (Positive, V.Vector, V."=");
   A : V.Vector := [1, 2, 3];
   Map : constant M.Map := [1 => 'a', 5 => 'b'];
   Names : constant Lists.List := ["one", "two", "three"];
   Nested : constant VV.Vector := [[1, 2], [3], []];
   Seen : Natural := 0;

   procedure Put (What : String; B : Boolean) is
   begin
      Put_Line (What & ": " & B'Image);
   end Put;

   function Test (E : Integer) return Boolean is
   begin
      Seen := Seen + 1;
      if E = 3 then
         raise Constraint_Error;
      end if;
      return E = 2;
   end Test;

   function All_Positive (X : V.Vector) return Boolean is
     (for all E of X => E > 0);

   subtype Sorted is V.Vector with Dynamic_Predicate =>
     (for all C in Sorted.Iterate =>
        V.To_Index (C) = 1 or else Sorted (V.To_Index (C) - 1) < Sorted (C));
begin
   Put ("elements", (for all E of A => E > 0));
   Put ("with a subtype", (for some E : Integer of A => E = 4));
   Put ("reverse and filter",
        (for some E of reverse A when E < 3 => E = 1));
   Put ("cursors", (for all C in A.Iterate => A (C) = V.To_Index (C)));
   Put ("cursors in reverse", (for some C in reverse A.Iterate => A (C) = 1));
   Put ("map", (for all E of Map => E in 'a' .. 'b'));
   Put ("keys", (for some C in Map.Iterate => M.Key (C) = 5));
   Put ("indefinite elements", (for some E of Names => E'Length = 5));
   Put ("nested", (for all E of Nested => (for all F of E => F > 0)));
   Put ("over a range", (for all I in 1 .. 2 => (for some E of A => E = I)));
   Put ("no elements",
        (for all E of V.Empty_Vector => E = 0)
          and not (for some E of V.Empty_Vector => E = 0));
   Put ("expression function", All_Positive (A));
   Put ("predicate", A in Sorted and V.Vector'([2, 1]) not in Sorted);

   --  The container can be changed again when the value is known early, and
   --  also after an exception
   Put ("stops", (for some E of A => Test (E)));
   Put_Line ("seen:" & Seen'Image);
   A.Append (4);
   begin
      Put ("exception", (for all E of A => not Test (E) or E = 2));
   exception
      when Constraint_Error =>
         Put_Line ("Constraint_Error");
   end;
   A.Append (5);
   begin
      Put ("tampering", (for all E of A => A.Element (E) = E
           and then (for some I in 1 .. 1 =>
                       V.Element (A.To_Cursor (I)) = 1)));
   end;
   Put_Line (A.Length'Image);
end Containers;
