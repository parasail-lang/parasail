with Ada.Containers.Hashed_Sets, Ada.Containers.Ordered_Sets;
with Ada.Containers.Vectors;
with Ada.Containers.Multiway_Trees;
with Ada.Text_IO; use Ada.Text_IO;
procedure Containers is
   pragma Conflict_Check_Policy (No_Conflict_Checks);
   function H (X : Integer) return Ada.Containers.Hash_Type is
     (Ada.Containers.Hash_Type (X)) with Nonblocking;
   package S is new Ada.Containers.Hashed_Sets (Integer, H, "=");
   package O is new Ada.Containers.Ordered_Sets (Integer);
   package V is new Ada.Containers.Vectors (Positive, Integer);
   package T is new Ada.Containers.Multiway_Trees (Integer);
   A : array (1 .. 100) of Integer := (others => 0);
   procedure Mark (X : S.Set; Y : O.Set) with Nonblocking is
   begin
      parallel for E of X loop
         A (E) := A (E) + 1;
      end loop;
      parallel (3) for C in Y.Iterate loop
         A (O.Element (C)) := A (O.Element (C)) + 1;
      end loop;
   end Mark;
   X : S.Set := [for I in 1 .. 50 => I];
   Y : O.Set := [for I in 30 .. 60 => I];
   W : V.Vector := [for I in 1 .. 10 => I];
   Tree : T.Tree;
   Sum : Integer := 0;
   Sums : array (1 .. 4) of Integer := (others => 0);
begin
   Mark (X, Y);
   for I of A loop Sum := Sum + I; end loop;
   Put_Line (Sum'Image);
   parallel (C in 1 .. 4) for E in W.Iterate loop
      Sums (C) := Sums (C) + W (E);
   end loop;
   for I of Sums loop Put (I'Image); end loop;
   New_Line;
   Tree.Insert_Child (Tree.Root, T.No_Element, 5);
   Tree.Insert_Child (Tree.Root, T.No_Element, 6);
   Tree.Insert_Child (T.First_Child (Tree.Root), T.No_Element, 7);
   parallel for E of Tree loop
      A (90 + E) := E;
   end loop;
   parallel for E in Tree.Iterate_Children (Tree.Root) loop
      A (80 + T.Element (E)) := 1;
   end loop;
   Put_Line (A (95)'Image & A (96)'Image & A (97)'Image
     & A (85)'Image & A (86)'Image & A (87)'Image);
   declare
      It : V.Vector_Iterator_Interfaces.Parallel_Reversible_Iterator'Class
        := W.Iterate;
   begin
      Put_Line (It.Is_Split'Image);
      It.Split_Into_Chunks (4);
      Put_Line (It.Chunk_Count'Image);
      Put_Line (W (It.First (2))'Image);
      It.Split_Into_Chunks (4);
      Put_Line ("Wrong");
   exception
      when Program_Error => Put_Line ("Program_Error");
   end;
end Containers;
