with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Vectors;
with Ada.Containers.Doubly_Linked_Lists;
with Ada.Containers.Ordered_Sets;
with Ada.Containers.Ordered_Maps;
with Ada.Containers.Hashed_Sets;
with Ada.Containers.Hashed_Maps;
with Ada.Containers.Indefinite_Vectors;
--  Aggregates for the containers of the language, RM A.18
procedure Library is
   use type Ada.Containers.Count_Type;
   package Vs is new Ada.Containers.Vectors (Positive, Integer);
   package Ls is new Ada.Containers.Doubly_Linked_Lists (Integer);
   package Ss is new Ada.Containers.Ordered_Sets (Integer);
   package Ms is new Ada.Containers.Ordered_Maps (Integer, Character);
   V : Vs.Vector := [1, 2, 3];
   L : Ls.List := [1, 2, 3];
   S : Ss.Set := [3, 2, 3];
   M : Ms.Map := [3 => 'c', 2 => 'x'];
   function Hash (X : Integer) return Ada.Containers.Hash_Type is
     (Ada.Containers.Hash_Type (X * 7));
   package Hs is new Ada.Containers.Hashed_Sets (Integer, Hash, "=");
   package Hm is new Ada.Containers.Hashed_Maps
     (Integer, Ss.Set, Hash, "=", Ss."=");
   package Iv is new Ada.Containers.Indefinite_Vectors (Positive, String);
   use type Vs.Vector, Ss.Set;
   H : Hs.Set := [];
   G : Hm.Map := [1 => [2, 3], 2 => [3], 3 => []];
   Sum : Integer := 0;
   N : constant Integer := Integer (V.Length) - 2;
begin
   for X of V loop Put (X'Image); end loop; New_Line;
   for X of L loop Put (X'Image); end loop; New_Line;
   for X of S loop Put (X'Image); end loop; New_Line;
   for X of M loop Put (X); end loop; New_Line;
   V := [for I in 1 .. 4 => I * I];
   Put_Line (Integer (V.Length)'Image & Vs.Element (V, 4)'Image & Boolean'Image (V = Vs.Vector'[1, 4, 9, 16]));
   V := [3 => 7, 1 | 2 => 5];
   for X of V loop Put (X'Image); end loop; New_Line;
   begin
      V := [2 => 7, 3 => 5];
   exception
      when Constraint_Error => Put_Line ("must begin at the first index");
   end;
   H := [for X of V => X + 1, for X of L when X > 1 => X];
   Put_Line (H.Length'Image & H.Contains (8)'Image);
   Put_Line (G (1).Length'Image & Boolean'Image (G (2) = Ss.Set'[3]));
   for X of Vs.Vector'[5, 6, 7] loop Sum := Sum + X; end loop;
   Put_Line (Sum'Image);
   V.Append (Vs.Vector'[8, 9]);
   Put_Line (V.Length'Image);
   for X of Iv.Vector'["a", "bcd", ""] loop Put ("<" & X & ">"); end loop;
   New_Line;
   M := [for X of S use X + 1 => 'q'];
   Put_Line (M.First_Key'Image & M.Last_Key'Image);
   declare
      N : constant Integer := 2;
      Chosen : Ss.Set := (if N = 2 then [4, 5] else []);
   begin
      Chosen := (case N is when 1 => [], when others => (if N = 2 then [6]
                                                         else [7, 8]));
      Put_Line (Chosen.First_Element'Image);
   end;
   begin
      M := [1 => 'a', N => 'b'];
   exception
      when Constraint_Error => Put_Line ("a key is there twice");
   end;
end Library;
