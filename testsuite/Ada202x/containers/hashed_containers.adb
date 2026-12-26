with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Hashed_Maps;
with Ada.Containers.Hashed_Sets;
use Ada.Containers;
procedure Hashed_Containers is
   function Hash (I : Integer) return Hash_Type is (Hash_Type (I) * 31);
   package IM is new Hashed_Maps (Integer, Integer, Hash, "=");
   package ISet is new Hashed_Sets (Integer, Hash, "=");
   use IM;
   M, N : Map; Sum : Integer := 0; T, U : ISet.Set;
begin
   for I in 1 .. 100 loop M.Include (I * 3, I); T.Include (I mod 7); end loop;
   for C in M.Iterate loop Sum := Sum + Key (C) * Element (C); end loop;
   Put_Line (Integer'Image (Sum) & Integer'Image (Integer (M.Length))
     & Integer'Image (Integer (T.Length)));
   for E of M loop E := E - 1; end loop;
   N := M; for I in 1 .. 90 loop N.Delete (I * 3); end loop;
   Sum := 0;
   for E of N loop Sum := Sum + E;
   end loop;
   Put_Line (Integer'Image (Sum));
   Put_Line (Integer'Image (M (30)) & Boolean'Image (N.Contains (30))
     & Boolean'Image (N.Contains (300)) & Boolean'Image (M = N));
   N := M;
   Put_Line (Boolean'Image (M = N));
   N (3) := 77;
   Put_Line (Boolean'Image (M = N));
   U := T;
   U.Exclude (3);
   Put_Line (Boolean'Image (U.Is_Subset (T)) & Boolean'Image (T.Is_Subset (U))
     & Boolean'Image (ISet."=" (U, T)));
   U := T.Difference (U);
   for E of U loop Put_Line (Integer'Image (E));
   end loop;
end Hashed_Containers;
