--  Extensions with discriminants

with Ada.Text_IO; use Ada.Text_IO;
procedure Extensions is
   package P is
      type Root is tagged record A : Integer := 1; end record;
      function Name (X : Root) return String is ("root");
      type D (N : Integer) is new Root with record B : Integer := N; end record;
      function Name (X : D) return String is ("d");
      function Get (I : Integer) return Root'Class;
   end P;
   package body P is
      function Get (I : Integer) return Root'Class is
      begin
         case I is
            when 1 => return X : Root;
            when 2 => return X : D (5) do X.A := 9; end return;
            when 3 => return X : Root'Class := D'(A => 3, N => 4, B => 7);
            when others => return D'(Root with N => 2, B => 3);
         end case;
      end Get;
   end P;
   use P;
   package R renames P;
   W : Root;
begin
   for I in 1 .. 4 loop
      declare
         X : Root'Class := Get (I);
      begin
         Put_Line (Name (X) & X.A'Image);
         if X in D then Put_Line (D (X).B'Image); end if;
      end;
   end loop;

   Root'Class (W) := Root'Class (Root'(A => 8));
   Put_Line (W.A'Image);
end Extensions;
