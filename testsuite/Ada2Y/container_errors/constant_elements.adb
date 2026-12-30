--  Elements of constant containers and of sets cannot be changed
with Ada.Containers.Ordered_Sets, Ada.Containers.Vectors, Ada.Text_IO; use Ada.Text_IO;
procedure Constant_Elements is
   package Sets is new Ada.Containers.Ordered_Sets (Integer);
   package Vecs is new Ada.Containers.Vectors (Positive, Integer);
   procedure Change (X : in out Integer) is begin X := X + 1; end Change;
   procedure Look (X : Integer) is begin Put_Line (X'Image); end Look;
   S : Sets.Set := [1, 2, 3];
   V : Vecs.Vector := [1, 2, 3];
   C : constant Vecs.Vector := [1, 2, 3];
begin
   Change (V (1)); V (2) := 5;
   for E of V loop E := E + 1; end loop;
   for E of V loop Look (E); end loop;
   Look (S (S.First));
   Change (V.Reference (1));
   Change (S (S.First));                          -- error
   S (S.First) := 3;                              -- error
   Change (S.Constant_Reference (S.First).Element.all);  -- error
   Change (C (1));                                -- error
   C (1) := 3;                                    -- error
   for E of C loop E := 3; end loop;              -- error
   for E of S loop E := 3; end loop;              -- error
   for E of S loop Change (E); end loop;          -- error
end Constant_Elements;
