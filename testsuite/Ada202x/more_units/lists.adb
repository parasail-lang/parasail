--  Doubly linked lists

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Doubly_Linked_Lists;
with Ada.Containers.Indefinite_Doubly_Linked_Lists;
procedure Lists is
   package Int_Lists is new Ada.Containers.Doubly_Linked_Lists (Integer);
   use Int_Lists;
   package Sorting is new Int_Lists.Generic_Sorting;
   package Names is new
     Ada.Containers.Indefinite_Doubly_Linked_Lists (String);
   L, M : List;
   C : Cursor;
   N : Names.List;
   procedure Show (X : List) is
   begin
      for E of X loop
         Put (Integer'Image (E));
      end loop;
      New_Line;
   end Show;
begin
   for I in 1 .. 5 loop
      L.Append (I * 7 mod 5);
   end loop;
   L.Prepend (9);
   Show (L);
   Sorting.Sort (L);
   Show (L);
   C := L.Find (3);
   L.Insert (C, 33, 2);
   M := L;
   L.Delete (C);
   Show (L);
   Show (M);
   M.Reverse_Elements;
   Show (M);
   M.Splice (M.First, L);
   Show (M);
   Put_Line (Boolean'Image (L.Is_Empty) & M.Length'Image);
   for P in M.Iterate loop
      if Element (P) = 33 then
         M.Replace_Element (P, 0);
      end if;
   end loop;
   Show (M);
   M.Swap_Links (M.First, M.Last);
   Show (M);
   N.Append ("one");
   N.Append ("three");
   for S of reverse N loop
      Put_Line (S);
   end loop;
   begin
      Put_Line (Element (C)'Image);
   exception
      when Constraint_Error => Put_Line ("ce");
   end;
end Lists;
