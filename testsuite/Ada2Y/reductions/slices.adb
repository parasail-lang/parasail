with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Vectors;
procedure Slices is
   --  Loops over a slice: the elements are variables, and the bounds are
   --  evaluated once
   package V is new Ada.Containers.Vectors (Positive, Integer);
   type Arr is array (Positive range <>) of V.Vector;
   type Color is (Red, Green, Blue);
   type Cs is array (Color range <>) of Integer;
   A : Arr (1 .. 3);
   C : Cs (Red .. Blue) := (1, 2, 3);
   function Make return Cs is ((4, 5, 6));
   S : String := "abcdef";
   K : constant Cs := (7, 8, 9);
   Calls : Integer := 0;
   function Last return Natural is
   begin
      Calls := Calls + 1;
      return 4;
   end Last;
begin
   A (2).Append (5);  A (3).Append (6);
   for X of A (2 .. 3) loop
      for Y of X loop Y := Y + 1; Put (Y'Image); end loop;
   end loop;
   for X of reverse C (Green .. Blue) loop X := X * 10; Put (X'Image); end loop;
   for X of C loop Put (X'Image); end loop;
   for X of S (2 .. 4) loop
      if X = 'c' then X := '*'; exit; end if;
      X := '-';
   end loop;
   Put (" " & S);
   for X of S (1 .. 0) loop Put ("no"); end loop;
   for X of K (Green .. Blue) loop Put (X'Image); end loop;
   for X of Make (Red .. Green) loop Put (X'Image); end loop;
   for X of S (2 .. 4) (3 .. 4) loop Put (X); end loop;
   New_Line;
   for X of S (2 .. Last) loop X := 'x'; end loop;
   Put_Line (S & Calls'Image);
   parallel (2) for X of S (3 .. Last) loop X := 'y'; end loop;
   Put_Line (S & Calls'Image);
   for X of S (6 .. Last + 3) loop X := 'z'; end loop;
exception
   when Constraint_Error => Put_Line (S & Calls'Image);
end Slices;
