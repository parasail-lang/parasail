--  Vectors, maps, sets and lists
with Ada.Containers.Vectors;
with Ada.Containers.Ordered_Maps;
with Ada.Containers.Ordered_Sets;
with Ada.Containers.Doubly_Linked_Lists;
with Ada.Containers.Indefinite_Hashed_Maps;
with Ada.Strings.Hash;
with Ada.Text_IO; use Ada.Text_IO;
procedure Collections is
   package Int_Vectors is new Ada.Containers.Vectors (Positive, Integer);
   package Sorting is new Int_Vectors.Generic_Sorting;
   package Int_Sets is new Ada.Containers.Ordered_Sets (Integer);
   package Char_Maps is new Ada.Containers.Ordered_Maps (Character, Natural);
   package Int_Lists is new Ada.Containers.Doubly_Linked_Lists (Integer);
   package Word_Maps is new Ada.Containers.Indefinite_Hashed_Maps
     (String, Integer, Ada.Strings.Hash, "=");
   use type Int_Sets.Set;
   use type Int_Vectors.Vector;
   V : Int_Vectors.Vector;
   A, B : Int_Sets.Set;
   M : Char_Maps.Map;
   L : Int_Lists.List;
   W : Word_Maps.Map;

   procedure Show (S : Int_Sets.Set) is
   begin
      for X of S loop Put (X'Image); end loop;
      New_Line;
   end Show;

   --  A function whose result is iterated must be called only once
   Calls : Natural := 0;
   function Doubled return Int_Vectors.Vector is
      Result : Int_Vectors.Vector;
   begin
      Calls := Calls + 1;
      for X of V loop
         Result.Append (2 * X);
      end loop;
      return Result;
   end Doubled;
begin
   for I in 1 .. 6 loop
      V.Append (I * 7 mod 10);
   end loop;
   V.Delete (2);
   V.Insert (Before => 1, New_Item => 99);
   for X of V loop Put (X'Image); end loop;
   New_Line;
   Sorting.Sort (V);
   V (2) := 50;
   for I in V.First_Index .. V.Last_Index loop Put (Integer'Image (V (I))); end loop;
   New_Line;
   for X of Doubled loop Put (X'Image); end loop;
   Put_Line (Calls'Image & V.Length'Image & V.Contains (99)'Image);
   for X of V loop X := X + 1; end loop;
   Put_Line (V.First_Element'Image & V.Last_Element'Image
             & Integer'Image (Integer (Int_Vectors.Length (V & V))));

   for I in 1 .. 5 loop
      A.Include (I);
      B.Include (2 * I);
   end loop;
   Show (A or B);
   Show (A and B);
   Show (A - B);
   Show (A xor B);

   for C of String'("mississippi") loop
      if M.Contains (C) then
         M (C) := M (C) + 1;
      else
         M.Insert (C, 1);
      end if;
   end loop;
   for C in M.Iterate loop
      Put (Char_Maps.Key (C) & Char_Maps.Element (C)'Image & " ");
   end loop;
   New_Line;

   for I in 1 .. 4 loop
      L.Prepend (I);
   end loop;
   declare
      C : Int_Lists.Cursor := L.Find (3);
   begin
      L.Insert (C, 33);
      L.Delete (C);
   end;
   for X of L loop Put (X'Image); end loop;
   New_Line;
   for X of reverse L loop Put (X'Image); end loop;
   New_Line;

   W.Insert ("one", 1);
   W.Insert ("three", 3);
   W.Include ("one", 11);
   Put_Line (Integer'Image (W ("one")) & W.Element ("three")'Image & W.Length'Image);
   begin
      W.Insert ("three", 4);
   exception
      when Constraint_Error => Put_Line ("already there");
   end;
end Collections;
